//! Build stamp (TAIGA-1-US-29): the commit this plugin was built from, the `playtest` tip it contains, and whether the
//! working tree had uncommitted changes. `src/common/build_stamp.rs` embeds it in the .nro as the text
//! `DTM-BUILD commit=<40 hex> base=<40 hex or none> dirty=<0|1> ;`, which `switch_control.py install` reads to refuse
//! plugins built on an old base, and the mod menu shows the short commit on its title.
//!
//! `DTM_BUILD_BASE` (set by the agent repo's `scripts/human_build.py`) names the base; otherwise it is the newest
//! commit of the local `playtest` branch that HEAD contains (`git merge-base HEAD playtest`).
use std::path::PathBuf;
use std::process::Command;

fn git(args: &[&str]) -> Option<String> {
    let out = Command::new("git").args(args).output().ok()?;
    if !out.status.success() {
        return None;
    }
    Some(String::from_utf8_lossy(&out.stdout).trim().to_string())
}

fn main() {
    let commit = git(&["rev-parse", "HEAD"]).unwrap_or_else(|| "unknown".into());
    let base = std::env::var("DTM_BUILD_BASE")
        .ok()
        .and_then(|b| git(&["rev-parse", &format!("{b}^{{commit}}")]))
        .or_else(|| git(&["merge-base", "HEAD", "refs/heads/playtest"]))
        .unwrap_or_else(|| "none".into());
    // Tracked files only: untracked scratch files don't change what is built.
    let dirty = git(&["status", "--porcelain", "--untracked-files=no"]).map_or(true, |s| !s.is_empty());

    println!("cargo:rustc-env=DTM_BUILD_COMMIT={commit}");
    println!("cargo:rustc-env=DTM_BUILD_BASE_COMMIT={base}");
    println!("cargo:rustc-env=DTM_BUILD_DIRTY={}", if dirty { "1" } else { "0" });

    // Rebuild the stamp when HEAD, the branch it points to, the index or the base override changes.
    println!("cargo:rerun-if-env-changed=DTM_BUILD_BASE");
    if let (Some(git_dir), Some(common)) =
        (git(&["rev-parse", "--absolute-git-dir"]), git(&["rev-parse", "--git-common-dir"]))
    {
        let git_dir = PathBuf::from(git_dir);
        let common = if PathBuf::from(&common).is_absolute() { PathBuf::from(common) } else { git_dir.join(common) };
        for p in [git_dir.join("HEAD"), git_dir.join("index"), common.join("packed-refs"), common.join("refs/heads/playtest")] {
            println!("cargo:rerun-if-changed={}", p.display());
        }
        if let Some(branch) = git(&["symbolic-ref", "-q", "HEAD"]) {
            println!("cargo:rerun-if-changed={}", common.join(branch).display());
        }
    }
    // Any source edit can change the dirty flag.
    for dir in ["src", "training_mod_consts", "training_mod_metrics", "training_mod_partner", "training_mod_sync", "training_mod_tui"] {
        println!("cargo:rerun-if-changed={dir}");
    }
}
