//! Direct Unix child execution reaping `rusage` metrics via `wait4` without wrapper processes.

use std::{
    fs::File,
    io::{Read, Seek, SeekFrom},
    path::Path,
    process::{Command, Stdio},
    time::{Duration, Instant},
};

use serde::{Deserialize, Serialize};
use thiserror::Error;

/// Resource accounting for a single child execution collected from `Instant` and `wait4`.
#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
pub struct ProcessSample {
    pub wall_seconds: f64,
    pub user_seconds: f64,
    pub sys_seconds: f64,
    pub max_rss_bytes: u64,
    pub minor_faults: u64,
    pub major_faults: u64,
}

/// Output and resource usage returned by one process invocation.
#[derive(Clone, Debug)]
pub struct ProcessRun {
    pub exit_code: Option<i32>,
    pub signal: Option<i32>,
    pub stdout: String,
    pub stderr: String,
    pub sample: ProcessSample,
}

/// Reusable scratch files avoiding pipe wakeups during timed benchmark executions.
pub struct CaptureBuffers {
    stdout_file: File,
    stderr_file: File,
}

impl CaptureBuffers {
    pub fn in_dir(scratch_dir: &Path) -> Result<Self, ProcessRunError> {
        let open = |name: &str| {
            File::options()
                .create(true)
                .truncate(true)
                .read(true)
                .write(true)
                .open(scratch_dir.join(name))
                .map_err(|err| ProcessRunError::Io(err.to_string()))
        };
        Ok(Self { stdout_file: open("child.stdout")?, stderr_file: open("child.stderr")? })
    }

    pub fn execute(
        &mut self, program: &Path, args: &[String], cwd: &Path, env_pairs: &[(String, String)],
    ) -> Result<ProcessRun, ProcessRunError> {
        Self::reset_file(&mut self.stdout_file)?;
        Self::reset_file(&mut self.stderr_file)?;

        let out_dup =
            self.stdout_file.try_clone().map_err(|err| ProcessRunError::Io(err.to_string()))?;
        let err_dup =
            self.stderr_file.try_clone().map_err(|err| ProcessRunError::Io(err.to_string()))?;

        let mut command = Command::new(program);
        command
            .args(args)
            .current_dir(cwd)
            .stdin(Stdio::null())
            .stdout(Stdio::from(out_dup))
            .stderr(Stdio::from(err_dup))
            .env("LC_ALL", "C");
        for (key, value) in env_pairs {
            command.env(key, value);
        }

        let started = Instant::now();
        let child = command.spawn().map_err(|err| ProcessRunError::Spawn {
            program: program.display().to_string(),
            message: err.to_string(),
        })?;
        let pid = child.id() as libc::pid_t;
        // Prevent `Child` handle confusion; `wait4` reaps `pid` directly below.
        std::mem::forget(child);

        let (raw_status, usage) = Self::wait4_reap(pid)?;
        let elapsed = started.elapsed();

        let stdout = Self::read_file(&mut self.stdout_file)?;
        let stderr = Self::read_file(&mut self.stderr_file)?;
        let (exit_code, signal) = Self::decode_wait_status(raw_status);

        Ok(ProcessRun {
            exit_code,
            signal,
            stdout,
            stderr,
            sample: Self::sample_from_rusage(elapsed, &usage),
        })
    }

    fn reset_file(file: &mut File) -> Result<(), ProcessRunError> {
        file.set_len(0).map_err(|err| ProcessRunError::Io(err.to_string()))?;
        file.seek(SeekFrom::Start(0)).map_err(|err| ProcessRunError::Io(err.to_string()))?;
        Ok(())
    }

    fn read_file(file: &mut File) -> Result<String, ProcessRunError> {
        file.seek(SeekFrom::Start(0)).map_err(|err| ProcessRunError::Io(err.to_string()))?;
        let mut bytes = Vec::new();
        file.read_to_end(&mut bytes).map_err(|err| ProcessRunError::Io(err.to_string()))?;
        Ok(String::from_utf8_lossy(&bytes).into_owned())
    }

    fn wait4_reap(pid: libc::pid_t) -> Result<(libc::c_int, libc::rusage), ProcessRunError> {
        let mut status: libc::c_int = 0;
        let mut usage: libc::rusage = unsafe { std::mem::zeroed() };
        loop {
            let ret = unsafe { libc::wait4(pid, &mut status, 0, &mut usage) };
            if ret == pid {
                return Ok((status, usage));
            }
            let err = std::io::Error::last_os_error();
            if err.kind() != std::io::ErrorKind::Interrupted {
                return Err(ProcessRunError::WaitFailed(err.to_string()));
            }
        }
    }

    fn decode_wait_status(status: libc::c_int) -> (Option<i32>, Option<i32>) {
        if libc::WIFEXITED(status) {
            (Some(libc::WEXITSTATUS(status)), None)
        } else if libc::WIFSIGNALED(status) {
            (None, Some(libc::WTERMSIG(status)))
        } else {
            (None, None)
        }
    }

    fn sample_from_rusage(elapsed: Duration, usage: &libc::rusage) -> ProcessSample {
        let timeval_secs = |tv: libc::timeval| tv.tv_sec as f64 + (tv.tv_usec as f64) * 1e-6;
        #[cfg(target_os = "macos")]
        let max_rss_bytes = usage.ru_maxrss.max(0) as u64;
        #[cfg(not(target_os = "macos"))]
        let max_rss_bytes = (usage.ru_maxrss.max(0) as u64).saturating_mul(1024);

        ProcessSample {
            wall_seconds: elapsed.as_secs_f64(),
            user_seconds: timeval_secs(usage.ru_utime),
            sys_seconds: timeval_secs(usage.ru_stime),
            max_rss_bytes,
            minor_faults: usage.ru_minflt.max(0) as u64,
            major_faults: usage.ru_majflt.max(0) as u64,
        }
    }
}

#[derive(Debug, Error)]
pub enum ProcessRunError {
    #[error("failed spawning `{program}`: {message}")]
    Spawn { program: String, message: String },
    #[error("wait4 failed: {0}")]
    WaitFailed(String),
    #[error("capture I/O failed: {0}")]
    Io(String),
}
