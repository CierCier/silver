//! The `agc` binary. The command line and the pipeline live in `agc::driver`.

// The frontend clones and drops AST nodes at a high rate; glibc malloc spent
// about a third of an -O0 build in malloc/free/consolidate.
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn main() {
    agc::driver::run(agc::driver::Cli::parse_args(std::env::args_os()));
}
