//! The `agc` binary. The command line and the pipeline live in `agc::driver`.

// The frontend clones and drops AST nodes at a high rate; glibc malloc spent
// about a third of an -O0 build in malloc/free/consolidate.
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn main() {
    let compile = || agc::driver::run(agc::driver::Cli::parse_args(std::env::args_os()));
    let compiler = std::thread::Builder::new()
        .name("main".to_string())
        .stack_size(agc::driver::STACK_BYTES)
        .spawn(compile);
    // The thread has already printed its panic.
    if compiler.expect("failed to start the compiler thread").join().is_err() {
        std::process::exit(101);
    }
}
