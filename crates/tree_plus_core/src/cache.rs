//! Opt-in cache for unfiltered outlines. Never trust timestamps for source identity.
use crate::extract::outline::Outline;
use std::{
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
    sync::atomic::{AtomicUsize, Ordering::Relaxed},
};

#[derive(Debug)]
pub struct Cache {
    root: PathBuf,
    salt: blake3::Hasher,
    hits: AtomicUsize,
    misses: AtomicUsize,
    errors: AtomicUsize,
}

impl Cache {
    pub fn open(root: PathBuf) -> io::Result<Self> {
        let mut builder = fs::DirBuilder::new();
        builder.recursive(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::DirBuilderExt;
            builder.mode(0o700);
        }
        builder.create(&root)?;
        let root = root.canonicalize()?;
        let exe = fs::metadata(std::env::current_exe()?)?;
        let mut salt = blake3::Hasher::new();
        salt.update(
            format!(
                "tprs-1:{}:{}:{:?}",
                env!("CARGO_PKG_VERSION"),
                exe.len(),
                exe.modified()?
            )
            .as_bytes(),
        );
        Ok(Self {
            root,
            salt,
            hits: 0.into(),
            misses: 0.into(),
            errors: 0.into(),
        })
    }

    pub fn directory(&self) -> &Path {
        &self.root
    }

    pub fn counts(&self) -> (usize, usize, usize) {
        (
            self.hits.load(Relaxed),
            self.misses.load(Relaxed),
            self.errors.load(Relaxed),
        )
    }

    pub(crate) fn key(&self, path: &Path, src: &str, no_macros: bool, deps: bool) -> PathBuf {
        let mut digest = self.salt.clone();
        digest.update(&[no_macros as u8, deps as u8]);
        digest.update(path.file_name().unwrap_or_default().as_encoded_bytes());
        digest.update(&[0]);
        digest.update(src.as_bytes());
        self.root.join(digest.finalize().to_hex().as_str())
    }

    pub(crate) fn read(&self, key: &Path) -> Option<Outline> {
        let value = fs::read(key)
            .ok()
            .and_then(|data| serde_json::from_slice::<Outline>(&data).ok())
            .filter(|o| {
                o.declarations.iter().enumerate().all(|(i, d)| {
                    d.parent.is_none_or(|p| p < i) && d.start_line > 0 && d.end_line >= d.start_line
                })
            });
        if value.is_some() {
            self.hits.fetch_add(1, Relaxed);
        } else {
            self.misses.fetch_add(1, Relaxed);
        }
        value
    }

    pub(crate) fn store(&self, key: &Path, value: &Outline) {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let tmp = key.with_extension(format!(
            "{}.{}",
            std::process::id(),
            NEXT.fetch_add(1, Relaxed)
        ));
        let write = || -> io::Result<()> {
            let mut opts = fs::OpenOptions::new();
            opts.write(true).create_new(true);
            #[cfg(unix)]
            {
                use std::os::unix::fs::OpenOptionsExt;
                opts.mode(0o600);
            }
            let mut file = opts.open(&tmp)?;
            file.write_all(&serde_json::to_vec(value)?)?;
            drop(file);
            fs::rename(&tmp, key)
        };
        if write().is_err() {
            let _ = fs::remove_file(&tmp);
            self.errors.fetch_add(1, Relaxed);
        }
    }
}
