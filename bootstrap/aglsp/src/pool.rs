//! Worker threads.

use crossbeam_channel::{Sender, unbounded};

type Job = Box<dyn FnOnce() + Send>;

/// Parsing recurses with the nesting of the source.
const STACK_BYTES: usize = 64 << 20;

pub struct Pool {
    jobs: Sender<Job>,
}

impl Pool {
    pub fn new(name: &str, threads: usize) -> std::io::Result<Self> {
        let (jobs, queue) = unbounded::<Job>();
        for _ in 0..threads {
            let queue = queue.clone();
            std::thread::Builder::new()
                .name(name.to_string())
                .stack_size(STACK_BYTES)
                .spawn(move || {
                    for job in queue {
                        // The job's owner notices the missing answer.
                        let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(job));
                    }
                })?;
        }
        Ok(Self { jobs })
    }

    pub fn run(&self, job: impl FnOnce() + Send + 'static) {
        // The workers live as long as the pool.
        let _ = self.jobs.send(Box::new(job));
    }
}
