use neco_rs_parser::format_targets::check_no_symlinks;
use std::{
    fs::{self, File, OpenOptions},
    io::{Read, Write},
    path::{Path, PathBuf},
    sync::atomic::{AtomicU64, Ordering},
};
static NEXT_TEMP: AtomicU64 = AtomicU64::new(0);

pub(super) struct Prepared {
    pub path: PathBuf,
    pub original: String,
    pub formatted: String,
    metadata: fs::Metadata,
    parent: File,
    anchored: PathBuf,
}
fn failure(path: &Path, e: impl std::fmt::Display) -> String {
    format!("{}: {e}", path.display())
}

#[cfg(target_os = "linux")]
fn open_parent(path: &Path) -> Result<(File, PathBuf), String> {
    use std::os::{fd::AsRawFd, unix::fs::OpenOptionsExt};
    // Linux O_DIRECTORY | O_NOFOLLOW. Anchor every component to the preceding
    // directory descriptor; a replaced parent symlink cannot redirect writes.
    let open_dir = |path: &Path| {
        OpenOptions::new()
            .read(true)
            .custom_flags(0x10000 | 0x20000)
            .open(path)
    };
    let absolute = if path.is_absolute() {
        path.to_path_buf()
    } else {
        std::env::current_dir()
            .map_err(|e| failure(path, e))?
            .join(path)
    };
    check_no_symlinks(&absolute).map_err(|e| e.to_string())?;
    let mut parent = open_dir(Path::new("/")).map_err(|e| failure(path, e))?;
    for component in absolute
        .parent()
        .ok_or_else(|| failure(path, "no parent"))?
        .components()
    {
        match component {
            std::path::Component::RootDir | std::path::Component::CurDir => {}
            std::path::Component::Normal(name) => {
                let next =
                    PathBuf::from(format!("/proc/self/fd/{}", parent.as_raw_fd())).join(name);
                parent = open_dir(&next).map_err(|e| failure(path, e))?;
            }
            _ => return Err(failure(path, "invalid path component")),
        }
    }
    let anchored = PathBuf::from(format!("/proc/self/fd/{}", parent.as_raw_fd())).join(
        absolute
            .file_name()
            .ok_or_else(|| failure(path, "no filename"))?,
    );
    Ok((parent, anchored))
}
#[cfg(not(target_os = "linux"))]
fn open_parent(path: &Path) -> Result<(File, PathBuf), String> {
    check_no_symlinks(path).map_err(|e| e.to_string())?;
    let parent = File::open(path.parent().ok_or_else(|| failure(path, "no parent"))?)
        .map_err(|e| failure(path, e))?;
    Ok((parent, path.to_path_buf()))
}
fn open_source(path: &Path) -> std::io::Result<File> {
    let mut options = OpenOptions::new();
    options.read(true);
    #[cfg(target_os = "linux")]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.custom_flags(0x20000 | 0x800);
    }
    options.open(path)
}
fn same_metadata(a: &fs::Metadata, b: &fs::Metadata) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        a.dev() == b.dev()
            && a.ino() == b.ino()
            && a.uid() == b.uid()
            && a.gid() == b.gid()
            && a.mode() == b.mode()
            && a.mtime() == b.mtime()
            && a.mtime_nsec() == b.mtime_nsec()
            && a.ctime() == b.ctime()
            && a.ctime_nsec() == b.ctime_nsec()
            && a.len() == b.len()
    }
    #[cfg(not(unix))]
    {
        a.len() == b.len()
            && a.modified().ok() == b.modified().ok()
            && a.permissions() == b.permissions()
    }
}
impl Prepared {
    pub fn read(path: &Path) -> Result<Self, String> {
        let (parent, anchored) = open_parent(path)?;
        let mut file = open_source(&anchored).map_err(|e| failure(path, e))?;
        let metadata = file.metadata().map_err(|e| failure(path, e))?;
        if !metadata.is_file() {
            return Err(failure(path, "expected a regular source file"));
        }
        let mut original = String::new();
        file.read_to_string(&mut original)
            .map_err(|e| failure(path, e))?;
        if !same_metadata(&metadata, &file.metadata().map_err(|e| failure(path, e))?) {
            return Err(failure(path, "source changed while reading"));
        }
        Ok(Self {
            path: path.to_path_buf(),
            original,
            formatted: String::new(),
            metadata,
            parent,
            anchored,
        })
    }
    pub fn verify(&self) -> Result<(), String> {
        let (current_parent, current_path) = open_parent(&self.path)?;
        if !same_directory(&self.parent, &current_parent).map_err(|e| failure(&self.path, e))? {
            return Err(failure(
                &self.path,
                "source directory changed during formatting",
            ));
        }
        let mut file = open_source(&current_path).map_err(|e| failure(&self.path, e))?;
        let mut current = String::new();
        let before = file.metadata().map_err(|e| failure(&self.path, e))?;
        file.read_to_string(&mut current)
            .map_err(|e| failure(&self.path, e))?;
        let after = file.metadata().map_err(|e| failure(&self.path, e))?;
        if !same_metadata(&self.metadata, &before)
            || !same_metadata(&before, &after)
            || current != self.original
        {
            return Err(failure(
                &self.path,
                "source changed during formatting; refusing to overwrite",
            ));
        }
        Ok(())
    }
    pub fn stage(&self) -> Result<Staged, String> {
        #[cfg(not(target_os = "linux"))]
        {
            return Err(failure(
                &self.path,
                "safe formatter writes currently require Linux; --check is available",
            ));
        }
        #[cfg(target_os = "linux")]
        {
            if self.metadata.permissions().readonly() {
                return Err(failure(&self.path, "source is read-only"));
            }
            for _ in 0..100 {
                let name = format!(
                    ".neco-fmt-{}-{}.tmp",
                    std::process::id(),
                    NEXT_TEMP.fetch_add(1, Ordering::Relaxed)
                );
                let path = self.anchored.parent().unwrap().join(name);
                use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
                let mut file = match OpenOptions::new()
                    .create_new(true)
                    .write(true)
                    .mode(0o600)
                    .open(&path)
                {
                    Ok(file) => file,
                    Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => continue,
                    Err(e) => return Err(failure(&self.path, e)),
                };
                let staged = Staged { path, active: true };
                file.write_all(self.formatted.as_bytes())
                    .and_then(|()| {
                        let staged_meta = file.metadata()?;
                        if staged_meta.uid() != self.metadata.uid()
                            || staged_meta.gid() != self.metadata.gid()
                        {
                            {
                                use std::os::fd::AsRawFd;
                                std::os::unix::fs::chown(
                                    format!("/proc/self/fd/{}", file.as_raw_fd()),
                                    Some(self.metadata.uid()),
                                    Some(self.metadata.gid()),
                                )?
                            };
                        }
                        Ok(())
                    })
                    .and_then(|()| file.set_permissions(self.metadata.permissions()))
                    .and_then(|()| file.sync_all())
                    .map_err(|e| failure(&self.path, e))?;
                return Ok(staged);
            }
            Err(failure(
                &self.path,
                "unable to allocate a formatter temporary file",
            ))
        }
    }
}
fn same_directory(a: &File, b: &File) -> std::io::Result<bool> {
    let (a, b) = (a.metadata()?, b.metadata()?);
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        Ok(a.dev() == b.dev() && a.ino() == b.ino())
    }
    #[cfg(not(unix))]
    {
        let _ = (a, b);
        Ok(true)
    }
}
pub(super) struct Staged {
    path: PathBuf,
    active: bool,
}
impl Staged {
    pub fn replace(mut self, original: &Prepared) -> Result<(), String> {
        fs::rename(&self.path, &original.anchored).map_err(|e| failure(&original.path, e))?;
        self.active = false;
        Ok(())
    }
}
impl Drop for Staged {
    fn drop(&mut self) {
        if self.active
            && let Err(error) = fs::remove_file(&self.path)
        {
            eprintln!(
                "fmt: failed to remove temporary file {}: {error}",
                self.path.display()
            );
        }
    }
}
