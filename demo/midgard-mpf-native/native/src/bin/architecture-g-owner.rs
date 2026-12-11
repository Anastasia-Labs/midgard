use std::path::PathBuf;

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    if let Some(pos) = args.iter().position(|a| a == "--inspect-root") {
        let Some(db_path) = args.get(pos + 1) else {
            eprintln!("--inspect-root requires a database directory path");
            std::process::exit(2);
        };
        match midgard_mpf_event_flat_wasm::inspect_db_root(db_path) {
            Ok(Some(root)) => {
                for byte in root {
                    print!("{byte:02x}");
                }
                println!();
                std::process::exit(0);
            }
            Ok(None) => {
                std::process::exit(3);
            }
            Err(error) => {
                eprintln!("{error}");
                std::process::exit(1);
            }
        }
    }

    if !args.iter().any(|argument| argument == "--rpc") {
        eprintln!(
            "architecture-g-owner runs as the node's child process; pass --rpc [--db <dir>] or --inspect-root <dir>"
        );
        std::process::exit(2);
    }

    let db_path: Option<PathBuf> = args.iter().position(|a| a == "--db").map(|pos| {
        args.get(pos + 1).map(PathBuf::from).unwrap_or_else(|| {
            eprintln!("--db requires a database directory path");
            std::process::exit(2);
        })
    });

    let result = match db_path {
        Some(path) => midgard_mpf_event_flat_wasm::run_owner_rpc_with_db(Some(path)),
        None => midgard_mpf_event_flat_wasm::run_owner_rpc(),
    };
    if let Err(error) = result {
        eprintln!("{error}");
        std::process::exit(1);
    }
}
