mod block_replay;
mod cbor;
mod ed25519;
mod hash;
mod native_script;
mod plutus_decode;
mod pool;
mod reject;
mod script_context;
mod stateful;
mod stateless;
mod tx_v1;

use std::panic::{catch_unwind, AssertUnwindSafe};
#[cfg(not(test))]
use std::sync::atomic::{AtomicUsize, Ordering};
#[cfg(not(test))]
use std::sync::OnceLock;
use std::{
    cell::RefCell,
    collections::{HashMap, VecDeque},
    rc::Rc,
    sync::{Arc, Condvar, Mutex, RwLock},
    thread,
};

#[cfg(not(test))]
use napi::{
    bindgen_prelude::{BigInt, BigInt64Array, Buffer, Result as NapiResult, Uint8Array},
    Env, JsObject,
};
#[cfg(not(test))]
use napi_derive::napi;
use pallas_crypto::hash::{Hash, Hasher};
use uplc::{
    ast::{Constant, Data, FakeNamedDeBruijn, NamedDeBruijn, Program, Term},
    machine::{
        cost_model::{initialize_cost_model_with_protocol, CostModel, ExBudget, ParamName},
        Error, Machine,
    },
    protocol::{
        self, ALONZO_PROTOCOL_VERSION, DIJKSTRA_PROTOCOL_VERSION, VAN_ROSSEM_PROTOCOL_VERSION,
    },
    Fragment, Language, PlutusData,
};

/// Upper bound on decoded programs kept per thread across calls.
const SCRIPT_CACHE_MAX_SCRIPTS: usize = 64;
/// Upper bound on total Flat bytes kept decoded per thread (~64 MB peak heap).
const SCRIPT_CACHE_MAX_SCRIPT_BYTES: usize = 256 * 1024;

/// Ledger slippage: budget is checked every 200 CEK steps unless strict_budget is set.
const LEDGER_SLIPPAGE: u32 = 200;

/// Match the default main-thread stack size so deep Plutus Data / UPLC ASTs
/// decode identically on async pool worker threads.
const ASYNC_WORKER_STACK_BYTES: usize = 8 * 1024 * 1024;
const MAX_ASYNC_POOL_THREADS: usize = 64;

type EvalJob = Box<dyn FnOnce() + Send + 'static>;

struct PoolQueue {
    jobs: VecDeque<EvalJob>,
    closed: bool,
}

struct EvalPool {
    queue: Arc<(Mutex<PoolQueue>, Condvar)>,
    threads: usize,
}

impl EvalPool {
    fn spawn(threads: usize) -> Result<Self, String> {
        let queue = Arc::new((
            Mutex::new(PoolQueue {
                jobs: VecDeque::new(),
                closed: false,
            }),
            Condvar::new(),
        ));
        let pool = Self { queue, threads };
        for index in 0..threads {
            let shared = Arc::clone(&pool.queue);
            thread::Builder::new()
                .name(format!("midgard-uplc-{index}"))
                .stack_size(ASYNC_WORKER_STACK_BYTES)
                .spawn(move || loop {
                    let job = {
                        let (lock, cvar) = &*shared;
                        let mut state = lock.lock().unwrap_or_else(|e| e.into_inner());
                        while state.jobs.is_empty() && !state.closed {
                            state = cvar.wait(state).unwrap_or_else(|e| e.into_inner());
                        }
                        match state.jobs.pop_front() {
                            Some(job) => job,
                            None => break,
                        }
                    };
                    let _ = catch_unwind(AssertUnwindSafe(job));
                })
                .map_err(|e| format!("Failed to spawn UPLC worker thread {index}: {e}"))?;
        }
        Ok(pool)
    }

    fn execute(&self, job: EvalJob) {
        let (lock, cvar) = &*self.queue;
        let mut state = lock.lock().unwrap_or_else(|e| e.into_inner());
        if !state.closed {
            state.jobs.push_back(job);
            cvar.notify_one();
        }
    }
}

impl Drop for EvalPool {
    fn drop(&mut self) {
        let (lock, cvar) = &*self.queue;
        let mut state = lock.lock().unwrap_or_else(|e| e.into_inner());
        state.closed = true;
        cvar.notify_all();
    }
}

fn resolve_async_pool_threads(
    configured: Option<&str>,
    available_cpus: usize,
) -> Result<usize, String> {
    if let Some(raw) = configured.map(str::trim).filter(|s| !s.is_empty()) {
        let parsed = raw
            .parse::<usize>()
            .map_err(|_| format!("MIDGARD_UPLC_NATIVE_THREADS must be an integer between 1 and {MAX_ASYNC_POOL_THREADS}"))?;
        if parsed == 0 || parsed > MAX_ASYNC_POOL_THREADS {
            return Err(format!(
                "MIDGARD_UPLC_NATIVE_THREADS must be between 1 and {MAX_ASYNC_POOL_THREADS}"
            ));
        }
        return Ok(parsed);
    }
    Ok(available_cpus.saturating_sub(2).clamp(1, 32))
}

#[cfg(not(test))]
static EVAL_POOL: OnceLock<EvalPool> = OnceLock::new();

#[cfg(not(test))]
static EVAL_POOL_INIT: Mutex<()> = Mutex::new(());

#[cfg(not(test))]
fn eval_pool() -> Result<&'static EvalPool, String> {
    if let Some(pool) = EVAL_POOL.get() {
        return Ok(pool);
    }
    let _guard = EVAL_POOL_INIT.lock().unwrap_or_else(|e| e.into_inner());
    if let Some(pool) = EVAL_POOL.get() {
        return Ok(pool);
    }
    let configured = std::env::var("MIDGARD_UPLC_NATIVE_THREADS").ok();
    let cpus = thread::available_parallelism()
        .map(usize::from)
        .unwrap_or(4);
    let threads = resolve_async_pool_threads(configured.as_deref(), cpus)?;
    let pool = EvalPool::spawn(threads)?;
    let _ = EVAL_POOL.set(pool);
    Ok(EVAL_POOL.get().expect("EVAL_POOL initialized under lock"))
}

/// The program succeeded.
pub const EVAL_OK: u32 = 0;
/// The program went over budget.
pub const EVAL_OUT_OF_BUDGET: u32 = 1;
/// The program failed, other than by going over budget.
pub const EVAL_FAILED: u32 = 2;
/// A Plutus V3 program returned something other than unit.
pub const EVAL_NOT_UNIT: u32 = 3;

static CACHED_COST_MODELS: RwLock<[Option<Arc<[i64]>>; 3]> = RwLock::new([None, None, None]);

fn shared_cost_model(language: u8, cost_model: &[i64]) -> Arc<[i64]> {
    let slot = match language {
        1 => Some(0),
        2 => Some(1),
        3 => Some(2),
        _ => None,
    };
    if let Some(index) = slot {
        if let Ok(guard) = CACHED_COST_MODELS.read() {
            if let Some(cached) = guard[index].as_ref() {
                if cached.as_ref() == cost_model {
                    return Arc::clone(cached);
                }
            }
        }
    }
    let shared: Arc<[i64]> = Arc::from(cost_model);
    if let Some(index) = slot {
        if let Ok(mut guard) = CACHED_COST_MODELS.write() {
            guard[index] = Some(Arc::clone(&shared));
        }
    }
    shared
}

type DecodedProgram = ((usize, usize, usize), Rc<Term<NamedDeBruijn>>);

struct CachedProgram {
    version: (usize, usize, usize),
    term: Rc<Term<NamedDeBruijn>>,
    flat_len: usize,
    last_used: u64,
}

#[derive(Default)]
struct ProgramCache {
    programs: HashMap<Hash<32>, CachedProgram>,
    flat_bytes: usize,
    clock: u64,
}

impl ProgramCache {
    fn program(&mut self, flat: &[u8]) -> Result<DecodedProgram, String> {
        self.clock += 1;
        let key = Hasher::<256>::hash(flat);

        if let Some(cached) = self.programs.get_mut(&key) {
            cached.last_used = self.clock;
            return Ok((cached.version, Rc::clone(&cached.term)));
        }

        let program: Program<NamedDeBruijn> = Program::<FakeNamedDeBruijn>::from_flat(flat)
            .map_err(|e| format!("Invalid flat program: {e}"))?
            .into();
        let version = program.version;
        let term = Rc::new(program.term);

        if flat.len() <= SCRIPT_CACHE_MAX_SCRIPT_BYTES {
            while self.programs.len() >= SCRIPT_CACHE_MAX_SCRIPTS
                || self.flat_bytes + flat.len() > SCRIPT_CACHE_MAX_SCRIPT_BYTES
            {
                let oldest = *self
                    .programs
                    .iter()
                    .min_by_key(|(_, cached)| cached.last_used)
                    .map(|(key, _)| key)
                    .expect("a full cache holds at least one program");

                if let Some(evicted) = self.programs.remove(&oldest) {
                    self.flat_bytes -= evicted.flat_len;
                }
            }

            self.flat_bytes += flat.len();
            self.programs.insert(
                key,
                CachedProgram {
                    version,
                    term: Rc::clone(&term),
                    flat_len: flat.len(),
                    last_used: self.clock,
                },
            );
        }

        Ok((version, term))
    }
}

thread_local! {
    static PROGRAM_CACHE: RefCell<ProgramCache> = RefCell::new(ProgramCache::default());
}

fn with_program_cache<T>(f: impl Fn(&mut ProgramCache) -> T) -> T {
    PROGRAM_CACHE
        .try_with(|cache| cache.try_borrow_mut().ok().map(|mut c| f(&mut c)))
        .ok()
        .flatten()
        .unwrap_or_else(|| {
            let mut fresh = ProgramCache::default();
            f(&mut fresh)
        })
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct CoreEvalResult {
    pub(crate) ok: bool,
    pub(crate) cpu: u64,
    pub(crate) mem: u64,
    pub(crate) error_kind: u32,
    pub(crate) logs: Vec<String>,
}

/// Plain JS object returned by `eval_program_raw`, matching the fields of
/// `@lucid-evolution/uplc`'s `EvalProgramResult` without wrapper allocation.
#[cfg(not(test))]
#[napi(object)]
pub struct EvalProgramResult {
    pub ok: bool,
    pub cpu: BigInt,
    pub mem: BigInt,
    #[napi(js_name = "error_kind")]
    pub error_kind: u32,
    pub logs: Vec<String>,
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn eval_program_with_data(
    program_flat: &[u8],
    args: Vec<Data>,
    language: u8,
    protocol_major_version: u16,
    cost_model: &[i64],
    budget_cpu: u64,
    budget_mem: u64,
    strict_budget: bool,
) -> Result<CoreEvalResult, String> {
    let (language, params) = match language {
        1 => (Language::PlutusV1, ParamName::V1.len()),
        2 => (Language::PlutusV2, ParamName::V2.len()),
        3 => (Language::PlutusV3, ParamName::V3.len()),
        _ => return Err(format!("Unsupported Plutus version {language}")),
    };

    if !(ALONZO_PROTOCOL_VERSION..=DIJKSTRA_PROTOCOL_VERSION).contains(&protocol_major_version) {
        return Err("Unsupported protocol major version".to_string());
    }

    if cost_model.len() != params {
        return Err(format!(
            "Expected {params} cost model parameters for {language:?} but got {}",
            cost_model.len()
        ));
    }

    let budget = ExBudget {
        cpu: i64::try_from(budget_cpu).map_err(|_| "CPU budget out of range")?,
        mem: i64::try_from(budget_mem).map_err(|_| "Memory budget out of range")?,
    };

    let (version, term) = with_program_cache(|cache| cache.program(program_flat))?;

    if !protocol::is_uplc_version_available(&language, protocol_major_version, version) {
        let (major, minor, patch) = version;
        return Err(format!(
            "UPLC {major}.{minor}.{patch} is not available to {language:?} at protocol version {protocol_major_version}"
        ));
    }

    let term = if args.is_empty() {
        Rc::try_unwrap(term).unwrap_or_else(|rc| (*rc).clone())
    } else {
        let mut iter = args.into_iter();
        let first = iter.next().expect("args is non-empty");
        let mut applied = Term::Apply {
            function: term,
            argument: Rc::new(Term::Constant(Constant::Data(first).into())),
        };
        for data in iter {
            applied = Term::Apply {
                function: Rc::new(applied),
                argument: Rc::new(Term::Constant(Constant::Data(data).into())),
            };
        }
        applied
    };
    let program = Program { version, term };

    let (error_kind, used, logs) = if !strict_budget {
        // Skip `discharge::value_as_term`: avoids discharge allocations and
        // prevents exponential-discharge DoS on shared CEK values.
        let eval = program.eval_as_with_protocol(
            &language,
            protocol_major_version,
            cost_model,
            Some(&budget),
        );
        let error_kind = match eval.error() {
            Some(Error::OutOfExError(_)) => EVAL_OUT_OF_BUDGET,
            Some(_) => EVAL_FAILED,
            None if language != Language::PlutusV3
                || matches!(eval.constant(), Some(Constant::Unit)) =>
            {
                EVAL_OK
            }
            None => EVAL_NOT_UNIT,
        };
        let used = eval.cost();
        let logs = eval
            .traces
            .into_iter()
            .filter_map(uplc::machine::Trace::unwrap_log)
            .collect();
        (error_kind, used, logs)
    } else {
        let costs =
            initialize_cost_model_with_protocol(&language, protocol_major_version, cost_model);
        let mut machine =
            Machine::new_with_protocol(language.clone(), protocol_major_version, costs, budget, 1);
        let result = machine.run_program(program);
        let used = budget - machine.ex_budget;
        let error_kind = match &result {
            Err(Error::OutOfExError(_)) => EVAL_OUT_OF_BUDGET,
            Err(_) | Ok(uplc::ast::Term::Error) => EVAL_FAILED,
            Ok(uplc::ast::Term::Constant(constant))
                if language != Language::PlutusV3
                    || matches!(constant.as_ref(), uplc::ast::Constant::Unit) =>
            {
                EVAL_OK
            }
            Ok(_) if language != Language::PlutusV3 => EVAL_OK,
            Ok(_) => EVAL_NOT_UNIT,
        };
        let logs = machine
            .traces
            .into_iter()
            .filter_map(uplc::machine::Trace::unwrap_log)
            .collect();
        (error_kind, used, logs)
    };

    Ok(CoreEvalResult {
        ok: error_kind == EVAL_OK,
        cpu: u64::try_from(used.cpu).unwrap_or(0),
        mem: u64::try_from(used.mem).unwrap_or(0),
        error_kind,
        logs,
    })
}

#[allow(clippy::too_many_arguments)]
fn eval_program_core<B: AsRef<[u8]>>(
    program_flat: &[u8],
    args_cbor: &[B],
    language: u8,
    protocol_major_version: u16,
    cost_model: &[i64],
    budget_cpu: u64,
    budget_mem: u64,
    strict_budget: bool,
) -> Result<CoreEvalResult, String> {
    let mut args = Vec::with_capacity(args_cbor.len());
    for arg in args_cbor {
        args.push(
            Data::decode_fragment(arg.as_ref())
                .map_err(|e| format!("Invalid Data argument: {e}"))?,
        );
    }
    eval_program_with_data(
        program_flat,
        args,
        language,
        protocol_major_version,
        cost_model,
        budget_cpu,
        budget_mem,
        strict_budget,
    )
}

struct OwnedTxRedeemerTask {
    script_index: usize,
    redeemer_cbor: Vec<u8>,
    script_info_cbor: Vec<u8>,
    budget_cpu: u64,
    budget_mem: u64,
}

#[allow(clippy::too_many_arguments)]
fn eval_tx_redeemer_chunk(
    tx_info: &PlutusData,
    scripts: &[Arc<[u8]>],
    chunk: &[(usize, OwnedTxRedeemerTask)],
    language: u8,
    protocol_major_version: u16,
    cost_model: &[i64],
    strict_budget: bool,
) -> Vec<(usize, Result<CoreEvalResult, String>)> {
    // Convert shared `PlutusData` once per worker chunk; subsequent clones per
    // redeemer are O(1) `Rc::clone` via `uplc::ast::Data`.
    let tx_info_data = Data::from(tx_info);
    let mut outcomes = Vec::with_capacity(chunk.len());
    for (task_idx, task) in chunk {
        let outcome = catch_unwind(AssertUnwindSafe(|| {
            let redeemer_data = Data::decode_fragment(&task.redeemer_cbor)
                .map_err(|e| format!("Invalid redeemer Data argument: {e}"))?;
            let script_info_data = Data::decode_fragment(&task.script_info_cbor)
                .map_err(|e| format!("Invalid scriptInfo Data argument: {e}"))?;
            let context = Data::constr(
                0,
                vec![tx_info_data.clone(), redeemer_data, script_info_data],
            );
            eval_program_with_data(
                &scripts[task.script_index],
                vec![context],
                language,
                protocol_major_version,
                cost_model,
                task.budget_cpu,
                task.budget_mem,
                strict_budget,
            )
        }))
        .unwrap_or_else(|_| Err("UPLC native evaluator panicked".to_string()));
        outcomes.push((*task_idx, outcome));
    }
    outcomes
}

#[cfg(not(test))]
impl From<CoreEvalResult> for EvalProgramResult {
    fn from(outcome: CoreEvalResult) -> Self {
        Self {
            ok: outcome.ok,
            cpu: BigInt::from(outcome.cpu),
            mem: BigInt::from(outcome.mem),
            error_kind: outcome.error_kind,
            logs: outcome.logs,
        }
    }
}

#[cfg(not(test))]
fn bigint_to_u64(value: BigInt, label: &str) -> Result<u64, String> {
    let (sign_bit, u64_val, lossless) = value.get_u64();
    if sign_bit || !lossless {
        return Err(format!("{label} budget out of range"));
    }
    Ok(u64_val)
}

#[cfg(not(test))]
fn parse_eval_scalars(
    language: u32,
    protocol_major_version: u32,
    budget_cpu: BigInt,
    budget_mem: BigInt,
) -> NapiResult<(u8, u16, u64, u64)> {
    let lang_u8 = u8::try_from(language)
        .map_err(|_| napi::Error::from_reason(format!("Unsupported Plutus version {language}")))?;
    let pv_u16 = u16::try_from(protocol_major_version)
        .map_err(|_| napi::Error::from_reason("Unsupported protocol major version"))?;
    let cpu_u64 = bigint_to_u64(budget_cpu, "CPU").map_err(napi::Error::from_reason)?;
    let mem_u64 = bigint_to_u64(budget_mem, "Memory").map_err(napi::Error::from_reason)?;
    Ok((lang_u8, pv_u16, cpu_u64, mem_u64))
}

#[cfg(not(test))]
#[napi(js_name = "eval_program_raw")]
#[allow(clippy::too_many_arguments)]
pub fn eval_program_raw(
    program_flat: Uint8Array,
    args_cbor: Vec<Uint8Array>,
    language: u32,
    protocol_major_version: u32,
    cost_model: BigInt64Array,
    budget_cpu: BigInt,
    budget_mem: BigInt,
    strict_budget: bool,
) -> NapiResult<EvalProgramResult> {
    let (lang_u8, pv_u16, cpu_u64, mem_u64) =
        parse_eval_scalars(language, protocol_major_version, budget_cpu, budget_mem)?;

    let outcome = catch_unwind(AssertUnwindSafe(|| {
        eval_program_core(
            program_flat.as_ref(),
            &args_cbor,
            lang_u8,
            pv_u16,
            cost_model.as_ref(),
            cpu_u64,
            mem_u64,
            strict_budget,
        )
    }))
    .map_err(|_| napi::Error::from_reason("UPLC native evaluator panicked"))?
    .map_err(napi::Error::from_reason)?;

    Ok(EvalProgramResult::from(outcome))
}

#[cfg(not(test))]
#[napi(js_name = "eval_program_raw_async")]
#[allow(clippy::too_many_arguments)]
pub fn eval_program_raw_async(
    env: Env,
    program_flat: Uint8Array,
    args_cbor: Vec<Uint8Array>,
    language: u32,
    protocol_major_version: u32,
    cost_model: BigInt64Array,
    budget_cpu: BigInt,
    budget_mem: BigInt,
    strict_budget: bool,
) -> NapiResult<JsObject> {
    let (lang_u8, pv_u16, cpu_u64, mem_u64) =
        parse_eval_scalars(language, protocol_major_version, budget_cpu, budget_mem)?;
    let pool = eval_pool().map_err(napi::Error::from_reason)?;

    let program_flat = program_flat.to_vec();
    let args_cbor: Vec<Vec<u8>> = args_cbor.iter().map(|arg| arg.to_vec()).collect();
    let cost_model = shared_cost_model(lang_u8, cost_model.as_ref());

    let (deferred, promise) = env.create_deferred::<EvalProgramResult, _>()?;
    pool.execute(Box::new(move || {
        let outcome = catch_unwind(AssertUnwindSafe(|| {
            eval_program_core(
                &program_flat,
                &args_cbor,
                lang_u8,
                pv_u16,
                &cost_model,
                cpu_u64,
                mem_u64,
                strict_budget,
            )
        }))
        .map_err(|_| napi::Error::from_reason("UPLC native evaluator panicked"))
        .and_then(|res| {
            res.map(EvalProgramResult::from)
                .map_err(napi::Error::from_reason)
        });
        match outcome {
            Ok(result) => deferred.resolve(|_| Ok(result)),
            Err(err) => deferred.reject(err),
        }
    }));

    Ok(promise)
}

#[cfg(not(test))]
#[napi(object)]
pub struct TxRedeemerEvalTask {
    #[napi(js_name = "scriptIndex")]
    pub script_index: u32,
    #[napi(js_name = "redeemerCbor")]
    pub redeemer_cbor: Uint8Array,
    #[napi(js_name = "scriptInfoCbor")]
    pub script_info_cbor: Uint8Array,
    #[napi(js_name = "budgetCpu")]
    pub budget_cpu: BigInt,
    #[napi(js_name = "budgetMem")]
    pub budget_mem: BigInt,
}

#[cfg(not(test))]
type BatchDeferred = napi::JsDeferred<
    Vec<EvalProgramResult>,
    Box<dyn FnOnce(Env) -> NapiResult<Vec<EvalProgramResult>> + Send>,
>;

#[cfg(not(test))]
fn resolve_batch(deferred: BatchDeferred, results: Vec<EvalProgramResult>) {
    deferred.resolve(Box::new(move |_| Ok(results)));
}

#[cfg(not(test))]
#[napi(js_name = "eval_tx_redeemers_async")]
#[allow(clippy::too_many_arguments)]
pub fn eval_tx_redeemers_async(
    env: Env,
    tx_info_cbor: Uint8Array,
    scripts: Vec<Uint8Array>,
    tasks: Vec<TxRedeemerEvalTask>,
    language: u32,
    protocol_major_version: u32,
    cost_model: BigInt64Array,
    strict_budget: bool,
) -> NapiResult<JsObject> {
    let lang_u8 = u8::try_from(language)
        .map_err(|_| napi::Error::from_reason(format!("Unsupported Plutus version {language}")))?;
    let pv_u16 = u16::try_from(protocol_major_version)
        .map_err(|_| napi::Error::from_reason("Unsupported protocol major version"))?;
    let pool = eval_pool().map_err(napi::Error::from_reason)?;

    let (deferred, promise): (BatchDeferred, JsObject) = env.create_deferred()?;
    if tasks.is_empty() {
        resolve_batch(deferred, Vec::new());
        return Ok(promise);
    }

    let script_count = scripts.len();
    let owned_scripts: Arc<[Arc<[u8]>]> = scripts
        .into_iter()
        .map(|s| Arc::<[u8]>::from(s.as_ref()))
        .collect::<Vec<_>>()
        .into();
    let mut owned_tasks = Vec::with_capacity(tasks.len());
    for task in tasks {
        let script_index = task.script_index as usize;
        if script_index >= script_count {
            return Err(napi::Error::from_reason(format!(
                "scriptIndex {script_index} out of bounds for {script_count} scripts"
            )));
        }
        let budget_cpu = bigint_to_u64(task.budget_cpu, "CPU").map_err(napi::Error::from_reason)?;
        let budget_mem =
            bigint_to_u64(task.budget_mem, "Memory").map_err(napi::Error::from_reason)?;
        owned_tasks.push(OwnedTxRedeemerTask {
            script_index,
            redeemer_cbor: task.redeemer_cbor.to_vec(),
            script_info_cbor: task.script_info_cbor.to_vec(),
            budget_cpu,
            budget_mem,
        });
    }
    let tx_info_cbor = tx_info_cbor.to_vec();
    let cost_model = shared_cost_model(lang_u8, cost_model.as_ref());
    let pool_threads = pool.threads;

    pool.execute(Box::new(move || {
        let decoded_tx_info = match catch_unwind(AssertUnwindSafe(|| {
            PlutusData::decode_fragment(&tx_info_cbor)
                .map_err(|e| format!("Invalid txInfo Data argument: {e}"))
        })) {
            Ok(Ok(data)) => Arc::new(data),
            Ok(Err(err)) => {
                deferred.reject(napi::Error::from_reason(err));
                return;
            }
            Err(_) => {
                deferred.reject(napi::Error::from_reason("UPLC native evaluator panicked"));
                return;
            }
        };

        let task_count = owned_tasks.len();
        if task_count == 1 || pool_threads <= 1 {
            let indexed: Vec<(usize, OwnedTxRedeemerTask)> =
                owned_tasks.into_iter().enumerate().collect();
            let outcomes = eval_tx_redeemer_chunk(
                &decoded_tx_info,
                &owned_scripts,
                &indexed,
                lang_u8,
                pv_u16,
                &cost_model,
                strict_budget,
            );
            let mut results = Vec::with_capacity(task_count);
            for (_, outcome) in outcomes {
                match outcome {
                    Ok(res) => results.push(EvalProgramResult::from(res)),
                    Err(err) => {
                        deferred.reject(napi::Error::from_reason(err));
                        return;
                    }
                }
            }
            resolve_batch(deferred, results);
            return;
        }

        let chunk_count = task_count.min(pool_threads);
        let mut chunks: Vec<Vec<(usize, OwnedTxRedeemerTask)>> =
            (0..chunk_count).map(|_| Vec::new()).collect();
        for (idx, task) in owned_tasks.into_iter().enumerate() {
            chunks[idx % chunk_count].push((idx, task));
        }
        let shared_results: Arc<Mutex<Vec<Option<Result<CoreEvalResult, String>>>>> =
            Arc::new(Mutex::new((0..task_count).map(|_| None).collect()));
        let remaining = Arc::new(AtomicUsize::new(chunk_count));
        let shared_deferred: Arc<Mutex<Option<BatchDeferred>>> =
            Arc::new(Mutex::new(Some(deferred)));

        let run_chunk =
            move |chunk: Vec<(usize, OwnedTxRedeemerTask)>,
                  tx_info: Arc<PlutusData>,
                  scripts: Arc<[Arc<[u8]>]>,
                  cost_model: Arc<[i64]>,
                  shared_results: Arc<Mutex<Vec<Option<Result<CoreEvalResult, String>>>>>,
                  remaining: Arc<AtomicUsize>,
                  shared_deferred: Arc<Mutex<Option<BatchDeferred>>>| {
                let outcomes = eval_tx_redeemer_chunk(
                    &tx_info,
                    &scripts,
                    &chunk,
                    lang_u8,
                    pv_u16,
                    &cost_model,
                    strict_budget,
                );
                {
                    let mut slots = shared_results.lock().unwrap_or_else(|e| e.into_inner());
                    for (idx, outcome) in outcomes {
                        slots[idx] = Some(outcome);
                    }
                }
                if remaining.fetch_sub(1, Ordering::AcqRel) == 1 {
                    let Some(deferred) = shared_deferred
                        .lock()
                        .unwrap_or_else(|e| e.into_inner())
                        .take()
                    else {
                        return;
                    };
                    let mut slots = shared_results.lock().unwrap_or_else(|e| e.into_inner());
                    let mut results = Vec::with_capacity(slots.len());
                    for slot in slots.drain(..) {
                        match slot {
                            Some(Ok(res)) => results.push(EvalProgramResult::from(res)),
                            Some(Err(err)) => {
                                deferred.reject(napi::Error::from_reason(err));
                                return;
                            }
                            None => {
                                deferred.reject(napi::Error::from_reason(
                                    "UPLC batch worker exited without producing a result",
                                ));
                                return;
                            }
                        }
                    }
                    resolve_batch(deferred, results);
                }
            };

        // Run the first chunk inline on this worker thread and fan out the rest.
        let mut iter = chunks.into_iter();
        let first_chunk = iter.next().expect("chunk_count >= 2");
        for chunk in iter {
            let tx_info = Arc::clone(&decoded_tx_info);
            let scripts = Arc::clone(&owned_scripts);
            let cost_model = Arc::clone(&cost_model);
            let shared_results = Arc::clone(&shared_results);
            let remaining = Arc::clone(&remaining);
            let shared_deferred = Arc::clone(&shared_deferred);
            pool.execute(Box::new(move || {
                run_chunk(
                    chunk,
                    tx_info,
                    scripts,
                    cost_model,
                    shared_results,
                    remaining,
                    shared_deferred,
                );
            }));
        }
        run_chunk(
            first_chunk,
            decoded_tx_info,
            owned_scripts,
            cost_model,
            shared_results,
            remaining,
            shared_deferred,
        );
    }));

    Ok(promise)
}

/// Exact same self-test vector set as `@lucid-evolution/uplc@0.5.3` so
/// `uplc_build_info().semanticsDigest` verifies bit-for-bit PV11 equivalence.
const SELF_TEST: &[(&str, &str, Option<&str>)] = &[
    (
        "indexArray",
        "[(force (builtin indexArray)) (con (array integer) [1, 2, 3]) (con integer 1)]",
        Some("(con integer 2)"),
    ),
    (
        "indexArray beyond Int64",
        "[(force (builtin indexArray)) (con (array integer) [1]) (con integer 18446744073709551616)]",
        None,
    ),
    (
        "lookupCoin",
        "[(builtin lookupCoin) (con bytestring #aa) (con bytestring #aa) (con value [(#aa, [(#aa, 100)]), (#bb, [(#aa, 1)])])]",
        Some("(con integer 100)"),
    ),
    (
        "case constr 2^32+1",
        "(case (constr 4294967297) (con integer 0) (con integer 1))",
        None,
    ),
    (
        "case constr 2^64-1",
        "(case (constr 18446744073709551615) (con integer 0))",
        None,
    ),
    (
        "case bool",
        "(case (con bool True) (con integer 0) (con integer 1))",
        Some("(con integer 1)"),
    ),
    (
        "sliceByteString 2^32",
        "[(builtin sliceByteString) (con integer 4294967296) (con integer 1) (con bytestring #00)]",
        Some("(con bytestring #)"),
    ),
    (
        "sliceByteString below Int64",
        "[(builtin sliceByteString) (con integer -9223372036854775809) (con integer 1) (con bytestring #00)]",
        None,
    ),
    (
        "indexByteString 2^32",
        "[(builtin indexByteString) (con bytestring #00) (con integer 4294967296)]",
        None,
    ),
    (
        "expModInteger",
        "[(builtin expModInteger) (con integer 3) (con integer 5) (con integer 7)]",
        Some("(con integer 5)"),
    ),
    (
        "verifySchnorrSecp256k1Signature short key",
        "[(builtin verifySchnorrSecp256k1Signature) (con bytestring #00) (con bytestring #) (con bytestring #00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000)]",
        None,
    ),
];

fn self_test() -> (String, Vec<&'static str>) {
    let language = Language::PlutusV3;
    let mut transcript = String::new();
    let mut failures = Vec::new();

    for (name, term, expected) in SELF_TEST {
        let program = uplc::parser::program(&format!("(program 1.1.0 {term})"))
            .ok()
            .and_then(|program| Program::<NamedDeBruijn>::try_from(program).ok());

        let Some(program) = program else {
            failures.push(*name);
            continue;
        };

        let mut machine = Machine::new_with_protocol(
            language.clone(),
            VAN_ROSSEM_PROTOCOL_VERSION,
            CostModel::default_for_language_and_protocol(&language, VAN_ROSSEM_PROTOCOL_VERSION),
            ExBudget::max(),
            LEDGER_SLIPPAGE,
        );

        let result = machine
            .run_program(program)
            .ok()
            .map(|term| term.to_pretty());
        let used = ExBudget::max() - machine.ex_budget;

        if result.as_deref() != *expected {
            failures.push(*name);
        }

        transcript.push_str(&format!(
            "{name}\t{}\t{}\t{}\n",
            result.as_deref().unwrap_or("error"),
            used.cpu,
            used.mem
        ));
    }

    (
        hex::encode(Hasher::<256>::hash(transcript.as_bytes())),
        failures,
    )
}

#[cfg(not(test))]
#[napi(js_name = "uplc_build_info")]
pub fn uplc_build_info() -> String {
    let (digest, failures) = self_test();

    format!(
        r#"{{"uplc":"{} {}","protocolMajorVersion":{},"costModelLengths":{{"PlutusV1":{},"PlutusV2":{},"PlutusV3":{}}},"semanticsDigest":"{}","selfTest":{}}}"#,
        env!("UPLC_VERSION"),
        env!("UPLC_SOURCE"),
        VAN_ROSSEM_PROTOCOL_VERSION,
        ParamName::V1.len(),
        ParamName::V2.len(),
        ParamName::V3.len(),
        digest,
        if failures.is_empty() {
            r#""pass""#.to_string()
        } else {
            format!(r#"{{"failed":["{}"]}}"#, failures.join(r#"",""#))
        },
    )
}

#[cfg(not(test))]
#[napi(object)]
pub struct StatelessBatchParamsNapi {
    #[napi(js_name = "expectedNetworkId")]
    pub expected_network_id: u32,
    #[napi(js_name = "minFeeA")]
    pub min_fee_a: BigInt,
    #[napi(js_name = "minFeeB")]
    pub min_fee_b: BigInt,
    #[napi(js_name = "skipConsensusCheck")]
    pub skip_consensus_check: Option<bool>,
    #[napi(js_name = "includeOutrefs")]
    pub include_outrefs: Option<bool>,
}

#[cfg(not(test))]
#[napi(object)]
pub struct StatefulBatchParamsNapi {
    #[napi(js_name = "expectedNetworkId")]
    pub expected_network_id: u32,
    #[napi(js_name = "minFeeA")]
    pub min_fee_a: BigInt,
    #[napi(js_name = "minFeeB")]
    pub min_fee_b: BigInt,
    #[napi(js_name = "nowCardanoSlotNo")]
    pub now_cardano_slot_no: BigInt,
    #[napi(js_name = "zeroTime")]
    pub zero_time: BigInt,
    #[napi(js_name = "zeroSlot")]
    pub zero_slot: BigInt,
    #[napi(js_name = "slotLength")]
    pub slot_length: BigInt,
    #[napi(js_name = "coinsPerUtxoByte")]
    pub coins_per_utxo_byte: Option<BigInt>,
    #[napi(js_name = "enforceScriptBudget")]
    pub enforce_script_budget: Option<bool>,
    #[napi(js_name = "skipConsensusCheck")]
    pub skip_consensus_check: Option<bool>,
    #[napi(js_name = "includeDeltas")]
    pub include_deltas: Option<bool>,
}

#[cfg(not(test))]
#[napi(object)]
pub struct BlockReplayParamsNapi {
    #[napi(js_name = "expectedNetworkId")]
    pub expected_network_id: u32,
    #[napi(js_name = "minFeeA")]
    pub min_fee_a: BigInt,
    #[napi(js_name = "minFeeB")]
    pub min_fee_b: BigInt,
    #[napi(js_name = "nowCardanoSlotNo")]
    pub now_cardano_slot_no: BigInt,
    #[napi(js_name = "zeroTime")]
    pub zero_time: BigInt,
    #[napi(js_name = "zeroSlot")]
    pub zero_slot: BigInt,
    #[napi(js_name = "slotLength")]
    pub slot_length: BigInt,
    #[napi(js_name = "coinsPerUtxoByte")]
    pub coins_per_utxo_byte: Option<BigInt>,
    #[napi(js_name = "enforceScriptBudget")]
    pub enforce_script_budget: Option<bool>,
    #[napi(js_name = "skipConsensusCheck")]
    pub skip_consensus_check: Option<bool>,
    #[napi(js_name = "includeNetDeltas")]
    pub include_net_deltas: Option<bool>,
    #[napi(js_name = "includeStepDeltas")]
    pub include_step_deltas: Option<bool>,
    #[napi(js_name = "failFastOnNormalReject")]
    pub fail_fast_on_normal_reject: Option<bool>,
}

#[cfg(not(test))]
fn parse_stateless_params(
    params: StatelessBatchParamsNapi,
) -> NapiResult<(stateless::StatelessParams, bool)> {
    let min_fee_a = bigint_to_u64(params.min_fee_a, "minFeeA").map_err(napi::Error::from_reason)?;
    let min_fee_b = bigint_to_u64(params.min_fee_b, "minFeeB").map_err(napi::Error::from_reason)?;
    Ok((
        stateless::StatelessParams {
            expected_network_id: u64::from(params.expected_network_id),
            min_fee_a,
            min_fee_b,
            skip_consensus_check: params.skip_consensus_check.unwrap_or(false),
        },
        params.include_outrefs.unwrap_or(false),
    ))
}

#[cfg(not(test))]
fn parse_stateful_params(
    params: StatefulBatchParamsNapi,
) -> NapiResult<(stateful::StatefulParams, bool)> {
    let min_fee_a = bigint_to_u64(params.min_fee_a, "minFeeA").map_err(napi::Error::from_reason)?;
    let min_fee_b = bigint_to_u64(params.min_fee_b, "minFeeB").map_err(napi::Error::from_reason)?;
    let now_cardano_slot_no = bigint_to_u64(params.now_cardano_slot_no, "nowCardanoSlotNo")
        .map_err(napi::Error::from_reason)?;
    let zero_time =
        bigint_to_u64(params.zero_time, "zeroTime").map_err(napi::Error::from_reason)?;
    let zero_slot =
        bigint_to_u64(params.zero_slot, "zeroSlot").map_err(napi::Error::from_reason)?;
    let slot_length =
        bigint_to_u64(params.slot_length, "slotLength").map_err(napi::Error::from_reason)?;
    let coins_per_utxo_byte = match params.coins_per_utxo_byte {
        Some(v) => bigint_to_u64(v, "coinsPerUtxoByte").map_err(napi::Error::from_reason)?,
        None => tx_v1::DEFAULT_COINS_PER_UTXO_BYTE,
    };
    Ok((
        stateful::StatefulParams {
            expected_network_id: u64::from(params.expected_network_id),
            min_fee_a,
            min_fee_b,
            now_cardano_slot_no,
            l1_slot_config: script_context::L1SlotConfig {
                zero_time,
                zero_slot,
                slot_length,
            },
            coins_per_utxo_byte,
            enforce_script_budget: params.enforce_script_budget.unwrap_or(true),
            skip_consensus_check: params.skip_consensus_check.unwrap_or(false),
        },
        params.include_deltas.unwrap_or(true),
    ))
}

#[cfg(not(test))]
fn parse_block_replay_params(
    params: BlockReplayParamsNapi,
) -> NapiResult<(stateful::StatefulParams, block_replay::BlockReplayOptions)> {
    let min_fee_a = bigint_to_u64(params.min_fee_a, "minFeeA").map_err(napi::Error::from_reason)?;
    let min_fee_b = bigint_to_u64(params.min_fee_b, "minFeeB").map_err(napi::Error::from_reason)?;
    let now_cardano_slot_no = bigint_to_u64(params.now_cardano_slot_no, "nowCardanoSlotNo")
        .map_err(napi::Error::from_reason)?;
    let zero_time =
        bigint_to_u64(params.zero_time, "zeroTime").map_err(napi::Error::from_reason)?;
    let zero_slot =
        bigint_to_u64(params.zero_slot, "zeroSlot").map_err(napi::Error::from_reason)?;
    let slot_length =
        bigint_to_u64(params.slot_length, "slotLength").map_err(napi::Error::from_reason)?;
    let coins_per_utxo_byte = match params.coins_per_utxo_byte {
        Some(v) => bigint_to_u64(v, "coinsPerUtxoByte").map_err(napi::Error::from_reason)?,
        None => tx_v1::DEFAULT_COINS_PER_UTXO_BYTE,
    };
    Ok((
        stateful::StatefulParams {
            expected_network_id: u64::from(params.expected_network_id),
            min_fee_a,
            min_fee_b,
            now_cardano_slot_no,
            l1_slot_config: script_context::L1SlotConfig {
                zero_time,
                zero_slot,
                slot_length,
            },
            coins_per_utxo_byte,
            enforce_script_budget: params.enforce_script_budget.unwrap_or(true),
            skip_consensus_check: params.skip_consensus_check.unwrap_or(false),
        },
        block_replay::BlockReplayOptions {
            include_net_deltas: params.include_net_deltas.unwrap_or(true),
            include_step_deltas: params.include_step_deltas.unwrap_or(false),
            fail_fast_on_normal_reject: params.fail_fast_on_normal_reject.unwrap_or(true),
        },
    ))
}

#[cfg(not(test))]
#[napi(js_name = "nativeValidationInfo")]
pub fn native_validation_info() -> NapiResult<String> {
    let threads = pool::native_thread_count().map_err(napi::Error::from_reason)?;
    Ok(format!(
        r#"{{"threads":{threads},"version":"v1","features":["stateless","stateful","block_replay","ed25519","plutus_v3","midgard_v1"]}}"#
    ))
}

#[cfg(not(test))]
#[napi(js_name = "verifyEd25519Native")]
pub fn verify_ed25519_native(vkey: Uint8Array, message: Uint8Array, signature: Uint8Array) -> bool {
    let vkey_arr: [u8; 32] = match vkey.as_ref().try_into() {
        Ok(a) => a,
        Err(_) => return false,
    };
    let sig_arr: [u8; 64] = match signature.as_ref().try_into() {
        Ok(a) => a,
        Err(_) => return false,
    };
    ed25519::verify_ledger_ed25519(&vkey_arr, message.as_ref(), &sig_arr)
}

#[cfg(not(test))]
#[napi(js_name = "checkBatchStateless")]
pub fn check_batch_stateless(
    packed_txs: Uint8Array,
    params: StatelessBatchParamsNapi,
) -> NapiResult<Buffer> {
    let (stateless_params, include_outrefs) = parse_stateless_params(params)?;
    let pool = pool::validation_pool().map_err(napi::Error::from_reason)?;
    let encoded = catch_unwind(AssertUnwindSafe(|| {
        let inputs = stateless::unpack_tx_batch(packed_txs.as_ref())?;
        let results = stateless::validate_batch_stateless(pool, &inputs, stateless_params);
        Ok::<Vec<u8>, String>(stateless::pack_stateless_results(&results, include_outrefs))
    }))
    .map_err(|_| napi::Error::from_reason("Native stateless batch validator panicked"))?
    .map_err(napi::Error::from_reason)?;
    Ok(Buffer::from(encoded))
}

#[cfg(not(test))]
#[napi(js_name = "checkBatchStatelessAsync")]
pub fn check_batch_stateless_async(
    env: Env,
    packed_txs: Uint8Array,
    params: StatelessBatchParamsNapi,
) -> NapiResult<JsObject> {
    let (stateless_params, include_outrefs) = parse_stateless_params(params)?;
    let pool = pool::validation_pool().map_err(napi::Error::from_reason)?;
    let owned_txs = packed_txs.to_vec();
    let (deferred, promise) = env.create_deferred::<Buffer, _>()?;
    pool.spawn(move || {
        let outcome = catch_unwind(AssertUnwindSafe(|| {
            let inputs = stateless::unpack_tx_batch(&owned_txs)?;
            let results = stateless::validate_batch_stateless(pool, &inputs, stateless_params);
            Ok::<Vec<u8>, String>(stateless::pack_stateless_results(&results, include_outrefs))
        }))
        .map_err(|_| napi::Error::from_reason("Native stateless batch validator panicked"))
        .and_then(|res| res.map_err(napi::Error::from_reason));
        match outcome {
            Ok(bytes) => deferred.resolve(|_| Ok(Buffer::from(bytes))),
            Err(err) => deferred.reject(err),
        }
    });
    Ok(promise)
}

#[cfg(not(test))]
#[napi(js_name = "validateBatchStateful")]
pub fn validate_batch_stateful(
    packed_txs: Uint8Array,
    utxo_snapshot: Uint8Array,
    params: StatefulBatchParamsNapi,
) -> NapiResult<Buffer> {
    let (stateful_params, include_deltas) = parse_stateful_params(params)?;
    let pool = pool::validation_pool().map_err(napi::Error::from_reason)?;
    let encoded = catch_unwind(AssertUnwindSafe(|| {
        let inputs = stateless::unpack_tx_batch(packed_txs.as_ref())?;
        let utxos = stateful::unpack_utxo_snapshot(utxo_snapshot.as_ref())?;
        let res = stateful::validate_batch_stateful(pool, &inputs, &utxos, stateful_params);
        Ok::<Vec<u8>, String>(stateful::pack_stateful_batch_result(&res, include_deltas))
    }))
    .map_err(|_| napi::Error::from_reason("Native stateful batch validator panicked"))?
    .map_err(napi::Error::from_reason)?;
    Ok(Buffer::from(encoded))
}

#[cfg(not(test))]
#[napi(js_name = "validateBatchStatefulAsync")]
pub fn validate_batch_stateful_async(
    env: Env,
    packed_txs: Uint8Array,
    utxo_snapshot: Uint8Array,
    params: StatefulBatchParamsNapi,
) -> NapiResult<JsObject> {
    let (stateful_params, include_deltas) = parse_stateful_params(params)?;
    let pool = pool::validation_pool().map_err(napi::Error::from_reason)?;
    let owned_txs = packed_txs.to_vec();
    let owned_utxos = utxo_snapshot.to_vec();
    let (deferred, promise) = env.create_deferred::<Buffer, _>()?;
    pool.spawn(move || {
        let outcome = catch_unwind(AssertUnwindSafe(|| {
            let inputs = stateless::unpack_tx_batch(&owned_txs)?;
            let utxos = stateful::unpack_utxo_snapshot(&owned_utxos)?;
            let res = stateful::validate_batch_stateful(pool, &inputs, &utxos, stateful_params);
            Ok::<Vec<u8>, String>(stateful::pack_stateful_batch_result(&res, include_deltas))
        }))
        .map_err(|_| napi::Error::from_reason("Native stateful batch validator panicked"))
        .and_then(|res| res.map_err(napi::Error::from_reason));
        match outcome {
            Ok(bytes) => deferred.resolve(|_| Ok(Buffer::from(bytes))),
            Err(err) => deferred.reject(err),
        }
    });
    Ok(promise)
}

#[cfg(not(test))]
#[napi(js_name = "replayBlockNative")]
pub fn replay_block_native(
    ordered_events: Uint8Array,
    pre_state_utxos: Uint8Array,
    params: BlockReplayParamsNapi,
) -> NapiResult<Buffer> {
    let (stateful_params, options) = parse_block_replay_params(params)?;
    let pool = pool::validation_pool().map_err(napi::Error::from_reason)?;
    let encoded = catch_unwind(AssertUnwindSafe(|| {
        let events = block_replay::unpack_block_events(ordered_events.as_ref())?;
        let utxos = stateful::unpack_utxo_snapshot(pre_state_utxos.as_ref())?;
        let res =
            block_replay::replay_block_native(pool, &events, &utxos, stateful_params, options);
        Ok::<Vec<u8>, String>(block_replay::pack_block_replay_result(&res))
    }))
    .map_err(|_| napi::Error::from_reason("Native block replay engine panicked"))?
    .map_err(napi::Error::from_reason)?;
    Ok(Buffer::from(encoded))
}

#[cfg(not(test))]
#[napi(js_name = "replayBlockNativeAsync")]
pub fn replay_block_native_async(
    env: Env,
    ordered_events: Uint8Array,
    pre_state_utxos: Uint8Array,
    params: BlockReplayParamsNapi,
) -> NapiResult<JsObject> {
    let (stateful_params, options) = parse_block_replay_params(params)?;
    let pool = pool::validation_pool().map_err(napi::Error::from_reason)?;
    let owned_events = ordered_events.to_vec();
    let owned_utxos = pre_state_utxos.to_vec();
    let (deferred, promise) = env.create_deferred::<Buffer, _>()?;
    pool.spawn(move || {
        let outcome = catch_unwind(AssertUnwindSafe(|| {
            let events = block_replay::unpack_block_events(&owned_events)?;
            let utxos = stateful::unpack_utxo_snapshot(&owned_utxos)?;
            let res =
                block_replay::replay_block_native(pool, &events, &utxos, stateful_params, options);
            Ok::<Vec<u8>, String>(block_replay::pack_block_replay_result(&res))
        }))
        .map_err(|_| napi::Error::from_reason("Native block replay engine panicked"))
        .and_then(|res| res.map_err(napi::Error::from_reason));
        match outcome {
            Ok(bytes) => deferred.resolve(|_| Ok(Buffer::from(bytes))),
            Err(err) => deferred.reject(err),
        }
    });
    Ok(promise)
}

#[cfg(test)]
mod tests {
    use super::*;
    use uplc::ast::{DeBruijn, Name};

    const UNIT: &[u8] = &[0xd8, 0x79, 0x80];
    const BUDGET: (u64, u64) = (10_000_000_000, 14_000_000);
    const PINNED_SEMANTICS_DIGEST: &str =
        "4bb8c1b89842447eeeec7886667322a0b673ee21dedebe43ab686688bc9aaecf";

    fn flat(program: &str) -> Vec<u8> {
        let program: Program<Name> = uplc::parser::program(program).unwrap();
        Program::<DeBruijn>::try_from(program)
            .unwrap()
            .to_flat()
            .unwrap()
    }

    fn v3_default_params() -> Vec<i64> {
        vec![100_000; ParamName::V3.len()]
    }

    #[test]
    fn self_test_matches_pinned_semantics_digest() {
        let (digest, failures) = self_test();
        assert_eq!(failures, Vec::<&str>::new());
        assert_eq!(digest, PINNED_SEMANTICS_DIGEST);
    }

    #[test]
    fn evaluates_program_and_reports_error_kinds() {
        let costs = v3_default_params();
        let ok_prog = flat(
            r#"(program 1.1.0 (lam ctx [(lam _ [(force (builtin trace)) (con string "ok") (con unit ())]) [(builtin unConstrData) ctx]]))"#,
        );
        let res = eval_program_core(
            &ok_prog,
            &[UNIT],
            3,
            VAN_ROSSEM_PROTOCOL_VERSION,
            &costs,
            BUDGET.0,
            BUDGET.1,
            false,
        )
        .unwrap();
        assert!(res.ok);
        assert_eq!(res.error_kind, EVAL_OK);
        assert_eq!(res.logs, vec!["ok".to_string()]);
        assert!(res.cpu > 0 && res.mem > 0);

        let err_prog = flat("(program 1.1.0 (lam ctx (error)))");
        let err_res = eval_program_core(
            &err_prog,
            &[UNIT],
            3,
            VAN_ROSSEM_PROTOCOL_VERSION,
            &costs,
            BUDGET.0,
            BUDGET.1,
            false,
        )
        .unwrap();
        assert!(!err_res.ok);
        assert_eq!(err_res.error_kind, EVAL_FAILED);

        let non_unit = flat("(program 1.1.0 (lam ctx (con bool True)))");
        let non_unit_res = eval_program_core(
            &non_unit,
            &[UNIT],
            3,
            VAN_ROSSEM_PROTOCOL_VERSION,
            &costs,
            BUDGET.0,
            BUDGET.1,
            false,
        )
        .unwrap();
        assert!(!non_unit_res.ok);
        assert_eq!(non_unit_res.error_kind, EVAL_NOT_UNIT);

        let oob_res = eval_program_core(
            &ok_prog,
            &[UNIT],
            3,
            VAN_ROSSEM_PROTOCOL_VERSION,
            &costs,
            1,
            1,
            false,
        )
        .unwrap();
        assert!(!oob_res.ok);
        assert_eq!(oob_res.error_kind, EVAL_OUT_OF_BUDGET);

        // Shared lambda closure whose naive discharge would be 2^25 nodes
        // finishes instantly because `!strict_budget` skips `discharge`.
        let nested = (0..25).fold("(lam x x)".to_string(), |acc, _| format!("[f {acc}]"));
        let shared_closure = flat(&format!(
            "(program 1.1.0 (lam _ [(lam f {nested}) (lam g (lam x [g [g x]]))]))"
        ));
        let non_discharge_res = eval_program_core(
            &shared_closure,
            &[UNIT],
            3,
            VAN_ROSSEM_PROTOCOL_VERSION,
            &costs,
            BUDGET.0,
            BUDGET.1,
            false,
        )
        .unwrap();
        assert!(!non_discharge_res.ok);
        assert_eq!(non_discharge_res.error_kind, EVAL_NOT_UNIT);
    }

    #[test]
    fn rejects_invalid_inputs_and_handles_deep_data() {
        let costs = v3_default_params();
        let prog = flat("(program 1.1.0 (lam ctx (con unit ())))");
        assert!(eval_program_core(&prog, &[UNIT], 0, 11, &costs, 1000, 1000, false).is_err());
        assert!(eval_program_core(&prog, &[UNIT], 3, 4, &costs, 1000, 1000, false).is_err());
        assert!(
            eval_program_core(&prog, &[UNIT], 3, 11, &costs[..349], 1000, 1000, false).is_err()
        );
        assert!(eval_program_core(&prog, &[UNIT], 3, 11, &costs, u64::MAX, 1000, false).is_err());

        // 100,000-deep nested Plutus Data list decodes and drops iteratively.
        let deep = hex::decode("81".repeat(100_000) + "00").unwrap();
        let res = eval_program_core(
            &prog,
            &[&deep],
            3,
            VAN_ROSSEM_PROTOCOL_VERSION,
            &costs,
            BUDGET.0,
            BUDGET.1,
            false,
        )
        .unwrap();
        assert_eq!(res.error_kind, EVAL_OK);
    }

    #[test]
    fn async_pool_scales_and_executes_concurrently_with_deep_data() {
        assert_eq!(resolve_async_pool_threads(None, 16).unwrap(), 14);
        assert_eq!(resolve_async_pool_threads(None, 2).unwrap(), 1);
        assert_eq!(resolve_async_pool_threads(None, 64).unwrap(), 32);
        assert_eq!(resolve_async_pool_threads(Some("6"), 16).unwrap(), 6);
        assert!(resolve_async_pool_threads(Some("0"), 16).is_err());
        assert!(resolve_async_pool_threads(Some("65"), 16).is_err());
        assert!(resolve_async_pool_threads(Some("abc"), 16).is_err());

        let pool = EvalPool::spawn(2).unwrap();
        assert_eq!(pool.threads, 2);
        let barrier = Arc::new(std::sync::Barrier::new(2));
        let (tx, rx) = std::sync::mpsc::channel();
        let costs = Arc::new(v3_default_params());
        let prog = Arc::new(flat("(program 1.1.0 (lam ctx (con unit ())))"));
        let deep = Arc::new(hex::decode("81".repeat(100_000) + "00").unwrap());

        for _ in 0..2 {
            let barrier = Arc::clone(&barrier);
            let tx = tx.clone();
            let costs = Arc::clone(&costs);
            let prog = Arc::clone(&prog);
            let deep = Arc::clone(&deep);
            pool.execute(Box::new(move || {
                // Both jobs must reach the barrier concurrently, proving 2 OS threads run in parallel.
                barrier.wait();
                let res = eval_program_core(
                    &prog,
                    &[&deep[..]],
                    3,
                    VAN_ROSSEM_PROTOCOL_VERSION,
                    &costs,
                    BUDGET.0,
                    BUDGET.1,
                    false,
                )
                .unwrap();
                tx.send(res).unwrap();
            }));
        }

        let first = rx.recv_timeout(std::time::Duration::from_secs(5)).unwrap();
        let second = rx.recv_timeout(std::time::Duration::from_secs(5)).unwrap();
        assert_eq!(first.error_kind, EVAL_OK);
        assert_eq!(second, first);

        // A panicking job must not kill its worker thread.
        pool.execute(Box::new(|| panic!("injected worker panic")));
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        pool.execute(Box::new(move || {
            done_tx.send(true).unwrap();
        }));
        assert!(done_rx
            .recv_timeout(std::time::Duration::from_secs(5))
            .unwrap());

        // Identical cost models share the same Arc allocation per language slot.
        let cm_a = shared_cost_model(3, &v3_default_params());
        let cm_b = shared_cost_model(3, &v3_default_params());
        assert!(Arc::ptr_eq(&cm_a, &cm_b));
        let cm_v2 = shared_cost_model(2, &vec![100_000; ParamName::V2.len()]);
        assert!(!Arc::ptr_eq(&cm_a, &cm_v2));
        assert!(Arc::ptr_eq(
            &cm_a,
            &shared_cost_model(3, &v3_default_params())
        ));
        let mut modified = v3_default_params();
        modified[0] = 42;
        let cm_c = shared_cost_model(3, &modified);
        assert!(!Arc::ptr_eq(&cm_a, &cm_c));
        assert_eq!(cm_c[0], 42);
    }

    #[test]
    fn tx_redeemer_batch_matches_single_program_eval_bit_for_bit() {
        let costs = v3_default_params();
        let tx_info_cbor = hex::decode("d8799f0102ff").unwrap();
        let redeemer_a = hex::decode("00").unwrap();
        let redeemer_b = hex::decode("07").unwrap();
        let info_a = hex::decode("d8799f41aaff").unwrap();
        let info_b = hex::decode("d87a9f41bbff").unwrap();

        let expected_a = format!(
            "d8799f{}{}{}ff",
            hex::encode(&tx_info_cbor),
            hex::encode(&redeemer_a),
            hex::encode(&info_a),
        );
        let expected_b = format!(
            "d8799f{}{}{}ff",
            hex::encode(&tx_info_cbor),
            hex::encode(&redeemer_b),
            hex::encode(&info_b),
        );
        // Each validator asserts `serialiseData(ctx)` equals the exact concatenated CBOR bytes.
        let prog_a: Arc<[u8]> = Arc::from(flat(&format!(
            "(program 1.1.0 (lam ctx (force [[[(force (builtin ifThenElse)) [[(builtin equalsByteString) [(builtin serialiseData) ctx]] (con bytestring #{expected_a})]] (delay (con unit ()))] (delay (error))])))"
        )));
        let prog_b: Arc<[u8]> = Arc::from(flat(&format!(
            "(program 1.1.0 (lam ctx (force [[[(force (builtin ifThenElse)) [[(builtin equalsByteString) [(builtin serialiseData) ctx]] (con bytestring #{expected_b})]] (delay (con unit ()))] (delay (error))])))"
        )));

        let tx_info = PlutusData::decode_fragment(&tx_info_cbor).unwrap();
        let scripts = vec![Arc::clone(&prog_a), Arc::clone(&prog_b)];
        let batch = eval_tx_redeemer_chunk(
            &tx_info,
            &scripts,
            &[
                (
                    0,
                    OwnedTxRedeemerTask {
                        script_index: 0,
                        redeemer_cbor: redeemer_a.clone(),
                        script_info_cbor: info_a.clone(),
                        budget_cpu: BUDGET.0,
                        budget_mem: BUDGET.1,
                    },
                ),
                (
                    1,
                    OwnedTxRedeemerTask {
                        script_index: 1,
                        redeemer_cbor: redeemer_b.clone(),
                        script_info_cbor: info_b.clone(),
                        budget_cpu: BUDGET.0,
                        budget_mem: BUDGET.1,
                    },
                ),
            ],
            3,
            VAN_ROSSEM_PROTOCOL_VERSION,
            &costs,
            false,
        );
        for (idx, (prog, expected_hex)) in [(&prog_a, &expected_a), (&prog_b, &expected_b)]
            .into_iter()
            .enumerate()
        {
            let full = hex::decode(expected_hex).unwrap();
            let single = eval_program_core(
                prog,
                &[full.as_slice()],
                3,
                VAN_ROSSEM_PROTOCOL_VERSION,
                &costs,
                BUDGET.0,
                BUDGET.1,
                false,
            )
            .unwrap();
            assert_eq!(batch[idx].0, idx);
            assert_eq!(batch[idx].1.as_ref().unwrap(), &single);
            assert!(single.ok);
        }
    }
}
