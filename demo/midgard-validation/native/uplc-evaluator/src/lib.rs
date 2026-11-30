use std::panic::{catch_unwind, AssertUnwindSafe};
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
    bindgen_prelude::{BigInt, BigInt64Array, Result as NapiResult, Uint8Array},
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
    Fragment, Language,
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
        let pool = Self { queue };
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
struct CoreEvalResult {
    ok: bool,
    cpu: u64,
    mem: u64,
    error_kind: u32,
    logs: Vec<String>,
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

    let term = if args_cbor.is_empty() {
        Rc::try_unwrap(term).unwrap_or_else(|rc| (*rc).clone())
    } else {
        let mut iter = args_cbor.iter();
        let first = Data::decode_fragment(iter.next().expect("args_cbor is non-empty").as_ref())
            .map_err(|e| format!("Invalid Data argument: {e}"))?;
        let mut applied = Term::Apply {
            function: term,
            argument: Rc::new(Term::Constant(Constant::Data(first).into())),
        };
        for arg in iter {
            let data = Data::decode_fragment(arg.as_ref())
                .map_err(|e| format!("Invalid Data argument: {e}"))?;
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
}
