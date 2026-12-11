use std::sync::{Mutex, OnceLock};
use std::thread;

/// Match the default main-thread stack size so deep Plutus Data / UPLC ASTs
/// decode identically across Rayon worker threads.
const VALIDATION_WORKER_STACK_BYTES: usize = 8 * 1024 * 1024;
const MAX_VALIDATION_THREADS: usize = 256;

pub fn resolve_native_threads(
    configured: Option<&str>,
    available_cpus: usize,
) -> Result<usize, String> {
    if let Some(raw) = configured.map(str::trim).filter(|s| !s.is_empty()) {
        let parsed = raw.parse::<usize>().map_err(|_| {
            format!(
                "MIDGARD_NATIVE_THREADS must be an integer between 1 and {MAX_VALIDATION_THREADS}"
            )
        })?;
        if parsed == 0 || parsed > MAX_VALIDATION_THREADS {
            return Err(format!(
                "MIDGARD_NATIVE_THREADS must be between 1 and {MAX_VALIDATION_THREADS}"
            ));
        }
        return Ok(parsed);
    }
    Ok(available_cpus.clamp(1, MAX_VALIDATION_THREADS))
}

struct ValidationPoolState {
    pool: rayon::ThreadPool,
    threads: usize,
}

static VALIDATION_POOL: OnceLock<ValidationPoolState> = OnceLock::new();
static VALIDATION_POOL_INIT: Mutex<()> = Mutex::new(());

fn validation_pool_state() -> Result<&'static ValidationPoolState, String> {
    if let Some(state) = VALIDATION_POOL.get() {
        return Ok(state);
    }
    let _guard = VALIDATION_POOL_INIT
        .lock()
        .unwrap_or_else(|e| e.into_inner());
    if let Some(state) = VALIDATION_POOL.get() {
        return Ok(state);
    }
    let configured = std::env::var("MIDGARD_NATIVE_THREADS").ok();
    let cpus = thread::available_parallelism()
        .map(usize::from)
        .unwrap_or(4);
    let threads = resolve_native_threads(configured.as_deref(), cpus)?;
    let pool = rayon::ThreadPoolBuilder::new()
        .num_threads(threads)
        .stack_size(VALIDATION_WORKER_STACK_BYTES)
        .thread_name(|idx| format!("midgard-val-{idx}"))
        .build()
        .map_err(|e| format!("Failed to build Rayon validation thread pool: {e}"))?;
    let _ = VALIDATION_POOL.set(ValidationPoolState { pool, threads });
    Ok(VALIDATION_POOL
        .get()
        .expect("VALIDATION_POOL initialized under lock"))
}

pub fn validation_pool() -> Result<&'static rayon::ThreadPool, String> {
    Ok(&validation_pool_state()?.pool)
}

pub fn native_thread_count() -> Result<usize, String> {
    Ok(validation_pool_state()?.threads)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn resolves_default_to_full_available_parallelism() {
        assert_eq!(resolve_native_threads(None, 32).unwrap(), 32);
        assert_eq!(resolve_native_threads(None, 64).unwrap(), 64);
        assert_eq!(resolve_native_threads(None, 1).unwrap(), 1);
        assert_eq!(resolve_native_threads(Some("12"), 32).unwrap(), 12);
        assert!(resolve_native_threads(Some("0"), 32).is_err());
        assert!(resolve_native_threads(Some("999"), 32).is_err());
        assert!(resolve_native_threads(Some("abc"), 32).is_err());
    }
}
