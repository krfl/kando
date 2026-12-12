//! A lock that lets one kando at a time work on a board.
//!
//! A command that changes the board reads it, changes it and writes it back.
//! Two of them doing that at the same moment can hand out the same card id,
//! and then the second save replaces the first card. On a git-synced board
//! they also run git in the same clone at once.

use std::fs::{File, OpenOptions};
use std::io;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use super::storage::{BoardContext, BoardMode, ensure_gitignore_entry};

/// Name of the lock file in a local board's `.kando/`.
pub(crate) const LOCK_FILE: &str = ".lock";

/// How long to sleep between two tries while another kando holds the lock.
const RETRY_EVERY: Duration = Duration::from_millis(20);

/// Held while a kando works on a board. Dropping it lets the next one in.
///
/// The operating system lets go of it when the process ends, however it ends,
/// so a crash cannot leave a board locked.
#[derive(Debug)]
pub struct BoardLock {
    /// `None` when the file system has no locks to give.
    file: Option<File>,
}

impl BoardLock {
    /// True when the file system has no locks to give, so that this one
    /// keeps nobody out. Worth telling the user, since two kando commands at
    /// once can then lose each other's changes, as they could before kando
    /// had a lock.
    pub fn locks_nothing(&self) -> bool {
        self.file.is_none()
    }

    /// The lock a file system without locks gives. For tests of what kando
    /// says about one, since such a file system is hard to come by.
    pub fn that_locks_nothing() -> Self {
        BoardLock { file: None }
    }
}

impl Drop for BoardLock {
    fn drop(&mut self) {
        // Closing the file lets go of the lock as well, but Windows may take
        // its time over that.
        if let Some(file) = &self.file {
            let _ = fs4::FileExt::unlock(file);
        }
    }
}

#[derive(Debug, thiserror::Error)]
pub enum LockError {
    /// Another kando still held the lock when the wait ran out.
    #[error("the board is in use by another kando")]
    Busy,
    /// The lock file could not be opened, for example because the board's
    /// folder is read-only or gone.
    #[error("could not lock the board: {0}")]
    Io(#[from] io::Error),
}

impl BoardContext {
    /// The file that is locked while a kando works on this board.
    ///
    /// A local board keeps it in `.kando/`. A git-synced board keeps it next
    /// to its shadow clone, because the clone may not exist yet and git only
    /// clones into an empty folder.
    pub fn lock_path(&self) -> PathBuf {
        match &self.mode {
            BoardMode::Local => self.kando_dir.join(LOCK_FILE),
            BoardMode::GitSync { shadow_root, .. } => shadow_root.with_extension("lock"),
        }
    }

    /// Lock the board, waiting up to `wait` for another kando to finish.
    ///
    /// Take it before loading the board and keep it until the change is saved
    /// and synced. A second call waits even when this process already holds
    /// the lock, so take it once and hold on to it.
    pub fn lock(&self, wait: Duration) -> Result<BoardLock, LockError> {
        let local = matches!(self.mode, BoardMode::Local);
        let lock = lock_file(&self.lock_path(), wait, !local)?;
        if lock.is_new && local {
            // Best effort. Without it the lock still works, the file just
            // shows up as untracked when `.kando/` is in a git repository.
            let _ = ensure_gitignore_entry(&self.kando_dir, LOCK_FILE);
        }
        Ok(lock.lock)
    }
}

/// Lock a shadow clone on behalf of a local board that syncs through it.
///
/// A git-synced board locks the same file as its board lock. So two
/// checkouts of one repository, each with a local board, take turns in the
/// shadow clone they share, and a git-synced checkout takes turns with them.
pub(crate) fn lock_shadow(shadow_path: &Path, wait: Duration) -> Result<BoardLock, LockError> {
    lock_file(&shadow_path.with_extension("lock"), wait, true).map(|lock| lock.lock)
}

struct Locked {
    lock: BoardLock,
    /// True when the lock file was made by this call.
    is_new: bool,
}

fn lock_file(path: &Path, wait: Duration, make_folder: bool) -> Result<Locked, LockError> {
    // The cache folder may not be there yet. The folder of a local board is
    // never made here: when it is gone the board is gone, and an empty folder
    // in its place would look like a board with no cards.
    if make_folder {
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent)?;
        }
    }
    let is_new = !path.exists();
    // Opened for writing although nothing is written. Someone who may not
    // write the lock file may not write the board either, and is better told
    // so here than by a save that fails halfway.
    let file = OpenOptions::new().write(true).create(true).truncate(false).open(path)?;

    let deadline = Instant::now() + wait;
    loop {
        // Called through the trait on purpose. From Rust 1.89 on `File` has
        // a `try_lock` of its own with another error type.
        match fs4::FileExt::try_lock(&file) {
            Ok(()) => return Ok(Locked { lock: BoardLock { file: Some(file) }, is_new }),
            Err(fs4::TryLockError::WouldBlock) => {
                if Instant::now() >= deadline {
                    return Err(LockError::Busy);
                }
                std::thread::sleep(RETRY_EVERY);
            }
            // Some file systems, network mounts among them, have no locks.
            // Carrying on without one is how kando worked before it had a
            // lock, and refusing to work there would help nobody.
            Err(fs4::TryLockError::Error(e)) if has_no_locks(&e) => {
                return Ok(Locked { lock: BoardLock { file: None }, is_new });
            }
            Err(fs4::TryLockError::Error(e)) => return Err(e.into()),
        }
    }
}

/// True for the errors a file system gives when it cannot lock files at all.
fn has_no_locks(error: &io::Error) -> bool {
    if error.kind() == io::ErrorKind::Unsupported {
        return true;
    }
    #[cfg(unix)]
    {
        use rustix::io::Errno;
        let no_locks = [Errno::NOTSUP, Errno::OPNOTSUPP, Errno::NOLCK, Errno::NOSYS];
        no_locks.iter().any(|errno| error.raw_os_error() == Some(errno.raw_os_error()))
    }
    #[cfg(windows)]
    {
        // ERROR_INVALID_FUNCTION and ERROR_NOT_SUPPORTED.
        matches!(error.raw_os_error(), Some(1 | 50))
    }
    #[cfg(not(any(unix, windows)))]
    {
        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::board::storage::init_board;
    use std::fs;
    use std::path::Path;

    const SOON: Duration = Duration::from_millis(60);
    const LONG: Duration = Duration::from_secs(20);

    fn local_board(root: &Path) -> BoardContext {
        let kando_dir = init_board(root, "Test", None).unwrap();
        BoardContext { kando_dir, project_root: root.to_path_buf(), mode: BoardMode::Local }
    }

    fn synced_board(root: &Path) -> BoardContext {
        let shadow_root = root.join("cache").join("0123456789abcdef");
        BoardContext {
            kando_dir: shadow_root.join(".kando"),
            project_root: root.join("project"),
            mode: BoardMode::GitSync { shadow_root, branch: "kando".into() },
        }
    }

    #[test]
    fn a_held_lock_keeps_the_next_one_out() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        let _held = ctx.lock(SOON).unwrap();
        assert!(matches!(ctx.lock(SOON), Err(LockError::Busy)));
    }

    #[test]
    fn dropping_the_lock_lets_the_next_one_in() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        drop(ctx.lock(SOON).unwrap());
        ctx.lock(SOON).unwrap();
    }

    #[test]
    fn a_second_lock_waits_for_the_first() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        let held = ctx.lock(SOON).unwrap();
        let hold_for = Duration::from_millis(200);
        let holder = std::thread::spawn(move || {
            std::thread::sleep(hold_for);
            drop(held);
        });

        let started = Instant::now();
        ctx.lock(LONG).unwrap();
        // The sleep can only run long, so a slow machine should not trip this.
        assert!(started.elapsed() >= hold_for - RETRY_EVERY, "got the lock after {:?}", started.elapsed());
        holder.join().unwrap();
    }

    #[test]
    fn no_wait_at_all_still_takes_a_free_lock() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        ctx.lock(Duration::ZERO).unwrap();
    }

    #[test]
    fn a_local_board_keeps_the_lock_file_in_its_folder_and_out_of_git() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        assert_eq!(ctx.lock_path(), ctx.kando_dir.join(".lock"));

        drop(ctx.lock(SOON).unwrap());
        drop(ctx.lock(SOON).unwrap());
        let ignored = fs::read_to_string(ctx.kando_dir.join(".gitignore")).unwrap();
        assert_eq!(ignored.lines().filter(|l| *l == ".lock").count(), 1, "{ignored:?}");
        assert!(ignored.lines().any(|l| l == "local.toml"), "{ignored:?}");
    }

    #[test]
    fn a_new_local_board_ignores_the_lock_file_from_the_start() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        assert!(!ctx.lock_path().exists());
        assert_eq!(fs::read_to_string(ctx.kando_dir.join(".gitignore")).unwrap(), "local.toml\n.lock\n");
    }

    #[test]
    fn a_board_made_before_there_was_a_lock_gets_the_ignore_entry_on_first_use() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        fs::write(ctx.kando_dir.join(".gitignore"), "local.toml\n").unwrap();

        drop(ctx.lock(SOON).unwrap());
        assert_eq!(fs::read_to_string(ctx.kando_dir.join(".gitignore")).unwrap(), "local.toml\n.lock\n");
    }

    #[test]
    fn an_ignore_entry_someone_removed_is_not_put_back() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        drop(ctx.lock(SOON).unwrap());
        fs::write(ctx.kando_dir.join(".gitignore"), "local.toml\n").unwrap();
        drop(ctx.lock(SOON).unwrap());
        assert_eq!(fs::read_to_string(ctx.kando_dir.join(".gitignore")).unwrap(), "local.toml\n");
    }

    #[test]
    fn a_git_synced_board_locks_next_to_its_shadow_clone() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = synced_board(dir.path());
        let BoardMode::GitSync { shadow_root, .. } = &ctx.mode else { unreachable!() };
        assert_eq!(ctx.lock_path(), dir.path().join("cache").join("0123456789abcdef.lock"));

        // Works before there is a clone and leaves the clone's folder alone,
        // so git can still clone into it.
        let _held = ctx.lock(SOON).unwrap();
        assert!(!shadow_root.exists());
        assert!(matches!(ctx.lock(SOON), Err(LockError::Busy)));
    }

    #[test]
    fn locking_a_board_whose_folder_is_gone_fails_and_does_not_bring_it_back() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        fs::remove_dir_all(&ctx.kando_dir).unwrap();

        assert!(matches!(ctx.lock(SOON), Err(LockError::Io(_))));
        assert!(!ctx.kando_dir.exists(), "an empty board folder was made");
    }

    #[test]
    fn a_file_system_without_locks_is_told_apart_from_a_real_failure() {
        assert!(has_no_locks(&io::Error::from(io::ErrorKind::Unsupported)));
        #[cfg(unix)]
        for errno in [rustix::io::Errno::NOTSUP, rustix::io::Errno::NOLCK] {
            assert!(has_no_locks(&io::Error::from_raw_os_error(errno.raw_os_error())), "{errno:?}");
        }
        assert!(!has_no_locks(&io::Error::from(io::ErrorKind::PermissionDenied)));
        assert!(!has_no_locks(&io::Error::other("something else went wrong")));
    }

    #[test]
    fn a_real_lock_says_that_it_locks() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = local_board(dir.path());
        assert!(!ctx.lock(SOON).unwrap().locks_nothing());
    }

    #[test]
    fn a_shadow_clone_is_locked_with_the_file_its_git_synced_board_uses() {
        let dir = tempfile::tempdir().unwrap();
        let ctx = synced_board(dir.path());
        let BoardMode::GitSync { shadow_root, .. } = &ctx.mode else { unreachable!() };

        let held = lock_shadow(shadow_root, SOON).unwrap();
        assert!(matches!(ctx.lock(SOON), Err(LockError::Busy)));
        drop(held);
        let _held = ctx.lock(SOON).unwrap();
        assert!(matches!(lock_shadow(shadow_root, SOON), Err(LockError::Busy)));
    }

    #[test]
    fn two_boards_do_not_share_a_lock() {
        let (a, b) = (tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap());
        let _held = local_board(a.path()).lock(SOON).unwrap();
        local_board(b.path()).lock(SOON).unwrap();
    }
}
