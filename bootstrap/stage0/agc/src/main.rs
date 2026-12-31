//! The `agc` binary. The command line and the pipeline live in `agc::driver`.

// The frontend clones and drops AST nodes at a high rate; glibc malloc spent
// about a third of an -O0 build in malloc/free/consolidate.
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn main() {
    let cli =
        agc::driver::Cli::try_parse_args(std::env::args_os()).unwrap_or_else(|error| error.exit());
    let compiler = std::thread::Builder::new()
        .name("main".to_string())
        .stack_size(agc::driver::STACK_BYTES)
        .spawn(move || agc::driver::run(cli));
    let status = match compiler.expect("failed to start the compiler thread").join() {
        Ok(Ok(status)) => status,
        Ok(Err(error)) => {
            error.report();
            2
        }
        // The thread has already printed its panic.
        Err(_) => 101,
    };
    std::process::exit(status);
}
