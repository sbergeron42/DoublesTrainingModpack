//! Auto-update at launch (TAIGA-1-US-15): on a real Switch, a release build looks for a newer Doubles Training Modpack
//! release on GitHub and asks Yes/No before downloading it, like the Training Modpack's own updater.
//!
//! Only real releases are offered, and only to real releases:
//! - A build checks only if it was built with `DTM_RELEASE_TAG` set to its own release tag
//!   (`DTM_RELEASE_TAG=v1.2.0 cargo skyline build --release`) and without a test feature. Every other build (the
//!   fleet's test builds, a plain `cargo skyline build`) never checks, so it can't replace a dev build on a test Switch.
//! - It offers the highest-versioned published release of sbergeron42/DoublesTrainingModpack whose tag is newer than the
//!   build's own (pre-releases too with Auto-Update on Beta) and that has a `libdubs_training_modpack.nro` asset. Drafts
//!   are never offered.
//! - The download must match the asset's size and GitHub's SHA-256 digest and be an NRO before it replaces the plugin.
//!   The replaced plugin is kept at `sd:/ultimate/TrainingModpack/update/libdubs_training_modpack.nro.previous`.
//!
//! Partner kit files: a release may also carry `doubles_partner_kits.zip` (see `kits_bundle`). Its SHA-256 is recorded in
//! `sd:/ultimate/TrainingModpack/partner/kits.sha256` once installed, and it is downloaded only when it differs from that:
//! with a newer release, or on its own when this build's own release has kits that aren't on the SD card. Each file is
//! checked after writing; the files it replaced are kept in `update/kits_previous` and put back (with the previous plugin)
//! if any step fails.
//!
//! Each launch writes what the check did to `sd:/ultimate/TrainingModpack/update_check.log`.
use std::fs;

use anyhow::{anyhow, bail, Result};
use serde_json::Value;

use crate::common::dialog;
use crate::common::http_fetch::fetch;
use crate::common::kits_bundle::{read_bundle, sha256_hex, KITS_ASSET_NAME, KIT_DIRS};
use crate::consts::*;
use crate::logging::*;

use training_mod_sync::*;

pub static CURRENT_VERSION: LazyLock<String> = LazyLock::new(|| {
    info!("Initialized lazy static value: CURRENT_VERSION");
    match get_current_version() {
        Ok(v) => v,
        Err(e) => panic!("Could not find current modpack version!: {}", e),
    }
});

/// This build's release tag, set only when building a release.
pub const RELEASE_TAG: Option<&str> = option_env!("DTM_RELEASE_TAG");

/// GitHub's release list. `DTM_RELEASES_URL` replaces it in a build made to test the updater against a local server;
/// never set it for a release.
const RELEASES_URL: &str = match option_env!("DTM_RELEASES_URL") {
    Some(url) => url,
    None => "https://api.github.com/repos/sbergeron42/DoublesTrainingModpack/releases?per_page=30",
};
const TEST_SOURCE: bool = option_env!("DTM_RELEASES_URL").is_some();
const USER_AGENT: &str = "DoublesTrainingModpack";
const ASSET_NAME: &str = "libdubs_training_modpack.nro";
const PLUGIN_PATH: &str =
    "sd:/atmosphere/contents/01006A800016E000/romfs/skyline/plugins/libdubs_training_modpack.nro";
const UPDATE_DIR: &str = "sd:/ultimate/TrainingModpack/update";
const DOWNLOAD_PATH: &str = "sd:/ultimate/TrainingModpack/update/libdubs_training_modpack.nro.download";
const PREVIOUS_PATH: &str = "sd:/ultimate/TrainingModpack/update/libdubs_training_modpack.nro.previous";
const PARTNER_DIR: &str = "sd:/ultimate/TrainingModpack/partner";
const KITS_RECORD: &str = "sd:/ultimate/TrainingModpack/partner/kits.sha256";
const KITS_STAGE: &str = "sd:/ultimate/TrainingModpack/update/kits";
const KITS_PREVIOUS: &str = "sd:/ultimate/TrainingModpack/update/kits_previous";
const LOG_PATH: &str = "sd:/ultimate/TrainingModpack/update_check.log";

/// A test feature in the build makes it a test build, even with a release tag. Add new test features here (a merge
/// with TAIGA-1-US-12 adds `jostle_probe`).
const TEST_BUILD: bool = cfg!(any(
    feature = "partner_test",
    feature = "partner_shadow_early",
    feature = "partner_hurt3d",
    feature = "partner_jostle",
    feature = "partner_log",
    feature = "doubles_debug_log",
    feature = "doubles_ui_diagnostics",
    feature = "dtm2_pane_dump",
    feature = "nav_service",
    feature = "outside_training_mode",
    feature = "layout_arc_from_file",
));

/// `v1.2.3` or `v1.2.3-beta.1`. A release sorts after its own pre-releases, and pre-releases compare part by part as in
/// semver: `beta.10` after `beta.9`, `rc.1` after `beta.10`.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Version {
    numbers: (u32, u32, u32),
    is_release: bool,
    pre: Vec<PreId>,
}

/// One dot-separated part of a pre-release tag. Numbers compare as numbers and sort before words (semver).
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
enum PreId {
    Num(u64),
    Word(String),
}

impl Version {
    pub fn parse(tag: &str) -> Option<Version> {
        let tag = tag.trim();
        let tag = tag.strip_prefix('v').or_else(|| tag.strip_prefix('V')).unwrap_or(tag);
        let (core, pre) = match tag.split_once('-') {
            Some((c, p)) => (c, p),
            None => (tag, ""),
        };
        let mut parts = core.split('.').map(|p| p.parse::<u32>());
        let major = parts.next()?.ok()?;
        let minor = parts.next().unwrap_or(Ok(0)).ok()?;
        let patch = parts.next().unwrap_or(Ok(0)).ok()?;
        if parts.next().is_some() {
            return None;
        }
        Some(Version {
            numbers: (major, minor, patch),
            is_release: pre.is_empty(),
            pre: if pre.is_empty() {
                Vec::new()
            } else {
                pre.split('.')
                    .map(|p| p.parse::<u64>().map(PreId::Num).unwrap_or_else(|_| PreId::Word(p.to_string())))
                    .collect()
            },
        })
    }
}

/// A release file: where to download it and what it must hash to.
#[derive(Debug, Clone)]
pub struct Asset {
    pub url: String,
    pub size: usize,
    pub sha256: String,
}

#[derive(Debug)]
pub struct Release {
    pub tag: String,
    pub version: Version,
    pub plugin: Asset,
    pub kits: Option<Asset>,
}

fn download(asset: &Asset) -> Result<Vec<u8>> {
    info!("Downloading {}", &asset.url);
    let bytes = fetch(&asset.url, &[("User-Agent", USER_AGENT), ("Accept", "application/octet-stream")], 300)?;
    check_asset(&bytes, asset)?;
    Ok(bytes)
}

fn check_asset(bytes: &[u8], asset: &Asset) -> Result<()> {
    if bytes.len() != asset.size {
        bail!("{} bytes, the release lists {}", bytes.len(), asset.size);
    }
    let got = sha256_hex(bytes);
    if !got.eq_ignore_ascii_case(&asset.sha256) {
        bail!("SHA-256 {got}, the release lists {}", asset.sha256);
    }
    Ok(())
}

fn check_plugin(bytes: &[u8], asset: &Asset) -> Result<()> {
    check_asset(bytes, asset)?;
    if bytes.get(0x10..0x14) != Some(b"NRO0".as_slice()) {
        bail!("not an NRO");
    }
    Ok(())
}

/// Moves `from` onto `to`, replacing it.
fn replace(from: &str, to: &str) -> std::io::Result<()> {
    if fs::rename(from, to).is_err() {
        if fs::metadata(to).is_ok() {
            fs::remove_file(to)?;
        }
        fs::rename(from, to)?;
    }
    Ok(())
}

/// A kit file written to the staging folder: its place and hash.
struct StagedKit {
    dir: &'static str,
    name: String,
    sha256: String,
}

/// Downloads the kits, unpacks them into `update/kits` and checks each file as written. Touches nothing in use.
fn stage_kits(asset: &Asset) -> Result<Vec<StagedKit>> {
    let bytes = download(asset).map_err(|e| anyhow!("kits: {e}"))?;
    let files = read_bundle(&bytes).map_err(|e| anyhow!("kits: {e}"))?;
    drop(bytes);
    let _ = fs::remove_dir_all(KITS_STAGE);
    for (dir, _) in KIT_DIRS {
        fs::create_dir_all(format!("{KITS_STAGE}/{dir}"))?;
    }
    let mut staged = Vec::with_capacity(files.len());
    for f in files {
        let path = format!("{KITS_STAGE}/{}/{}", f.dir, f.name);
        fs::write(&path, &f.data)?;
        if fs::read(&path)? != f.data {
            bail!("kits: {}/{} differs after writing", f.dir, f.name);
        }
        staged.push(StagedKit { dir: f.dir, name: f.name, sha256: sha256_hex(&f.data) });
    }
    Ok(staged)
}

/// A kit file put in place: whether it replaced one (kept in `update/kits_previous`).
struct Placed {
    target: String,
    previous: Option<String>,
}

fn restore_kits(placed: &[Placed]) {
    for p in placed.iter().rev() {
        match &p.previous {
            Some(prev) => {
                let _ = fs::copy(prev, &p.target);
            }
            None => {
                let _ = fs::remove_file(&p.target);
            }
        }
    }
}

/// Moves the staged kits into `partner/` and records the bundle's hash. On any failure the replaced files are put back.
fn place_kits(staged: &[StagedKit], bundle_sha256: &str) -> Result<usize> {
    let _ = fs::remove_dir_all(KITS_PREVIOUS);
    for (dir, _) in KIT_DIRS {
        fs::create_dir_all(format!("{KITS_PREVIOUS}/{dir}"))?;
        fs::create_dir_all(format!("{PARTNER_DIR}/{dir}"))?;
    }
    let mut placed: Vec<Placed> = Vec::with_capacity(staged.len());
    let result = (|| -> Result<()> {
        for s in staged {
            let target = format!("{PARTNER_DIR}/{}/{}", s.dir, s.name);
            let previous = if fs::metadata(&target).is_ok() {
                let prev = format!("{KITS_PREVIOUS}/{}/{}", s.dir, s.name);
                fs::copy(&target, &prev)?;
                Some(prev)
            } else {
                None
            };
            placed.push(Placed { target: target.clone(), previous });
            replace(&format!("{KITS_STAGE}/{}/{}", s.dir, s.name), &target)?;
            if sha256_hex(&fs::read(&target)?) != s.sha256 {
                bail!("{}/{} differs after moving it into place", s.dir, s.name);
            }
        }
        fs::write(KITS_RECORD, format!("{bundle_sha256}\n"))?;
        Ok(())
    })();
    if let Err(e) = result {
        restore_kits(&placed);
        bail!("kits: {e}; the previous kit files are back");
    }
    let _ = fs::remove_dir_all(KITS_STAGE);
    Ok(staged.len())
}

/// Downloads and checks everything first, then replaces the plugin, then the kits. Returns how many kit files it placed.
/// On failure the staged kits are deleted too (31 MB for the full set).
fn install(plugin: Option<&Asset>, kits: Option<&Asset>) -> Result<usize> {
    let result = install_steps(plugin, kits);
    if result.is_err() {
        let _ = fs::remove_dir_all(KITS_STAGE);
    }
    result
}

fn install_steps(plugin: Option<&Asset>, kits: Option<&Asset>) -> Result<usize> {
    fs::create_dir_all(UPDATE_DIR)?;
    let staged = match kits {
        Some(k) => Some(stage_kits(k)?),
        None => None,
    };
    if let Some(asset) = plugin {
        let bytes = download(asset)?;
        check_plugin(&bytes, asset)?;
        fs::write(DOWNLOAD_PATH, &bytes)?;
        drop(bytes);
        // What reached the SD card, not just what was received.
        check_plugin(&fs::read(DOWNLOAD_PATH)?, asset).map_err(|e| anyhow!("the written file differs: {e}"))?;
        fs::copy(PLUGIN_PATH, PREVIOUS_PATH)?;
        if let Err(e) = replace(DOWNLOAD_PATH, PLUGIN_PATH) {
            // Never leave the plugin folder without the mod.
            let _ = fs::copy(PREVIOUS_PATH, PLUGIN_PATH);
            bail!("could not move the download into place: {e}");
        }
        if let Err(e) = check_plugin(&fs::read(PLUGIN_PATH)?, asset) {
            let _ = fs::copy(PREVIOUS_PATH, PLUGIN_PATH);
            bail!("the installed plugin differs, the previous one is back: {e}");
        }
    }
    match (staged, kits) {
        (Some(staged), Some(k)) => place_kits(&staged, &k.sha256).map_err(|e| {
            if plugin.is_some() {
                // The new plugin may need the new kits: go back to the previous pair.
                let _ = fs::copy(PREVIOUS_PATH, PLUGIN_PATH);
                anyhow!("{e}; the previous plugin is back")
            } else {
                e
            }
        }),
        _ => Ok(0),
    }
}

fn get_update_policy() -> UpdatePolicy {
    read_with(&MENU, |m| m.update_policy)
}

/// The newest published release with the plugin asset (pre-releases only when `beta`).
fn get_release(beta: bool) -> Result<Release> {
    let body = fetch(RELEASES_URL, &[("User-Agent", USER_AGENT), ("Accept", "application/vnd.github+json")], 20)?;
    let json: Vec<Value> = serde_json::from_slice(&body)?;
    newest_release(&json, beta).ok_or_else(|| anyhow!("no release with {ASSET_NAME} found"))
}

fn asset(release: &Value, name: &str) -> Option<Option<Asset>> {
    let Some(a) = release["assets"].as_array()?.iter().find(|a| a["name"].as_str() == Some(name)) else {
        return Some(None);
    };
    // An asset without GitHub's digest can't be checked: the release is skipped (outer None).
    Some(Some(Asset {
        url: a["url"].as_str()?.to_string(),
        size: a["size"].as_u64()? as usize,
        sha256: a["digest"].as_str()?.strip_prefix("sha256:")?.to_string(),
    }))
}

pub fn newest_release(json: &[Value], beta: bool) -> Option<Release> {
    json.iter()
        .filter(|r| !r["draft"].as_bool().unwrap_or(true))
        .filter(|r| beta || !r["prerelease"].as_bool().unwrap_or(true))
        .filter_map(|r| {
            let tag = r["tag_name"].as_str()?;
            Some(Release {
                tag: tag.to_string(),
                version: Version::parse(tag)?,
                plugin: asset(r, ASSET_NAME)??,
                kits: asset(r, KITS_ASSET_NAME)?,
            })
        })
        .max_by(|a, b| a.version.cmp(&b.version))
}

/// The SHA-256 of the kits bundle last installed by the updater, if any.
fn installed_kits() -> Option<String> {
    fs::read_to_string(KITS_RECORD).ok().map(|s| s.trim().to_ascii_lowercase())
}

/// The release's kits when they differ from the installed ones.
fn kits_needed(release: &Release) -> Option<&Asset> {
    let installed = installed_kits();
    release.kits.as_ref().filter(|k| installed.as_deref() != Some(k.sha256.to_ascii_lowercase().as_str()))
}

fn megabytes(bytes: usize) -> String {
    format!("{:.1} MB", bytes as f64 / 1_000_000.0)
}

fn user_wants_to_install(release: &Release, current: &str, kits: Option<&Asset>) -> bool {
    let kits_line = match kits {
        Some(k) => format!("It comes with new partner kit files ({}).\n\n", megabytes(k.size)),
        None => String::new(),
    };
    dialog::no_yes(
        format!(
            "Doubles Training Modpack {} is available.\n\
            You have {}.\n\n\
            {}\
            Do you want to download and install it?",
            release.tag, current, kits_line
        ),
        false,
    )
}

fn user_wants_kits(release: &Release, kits: &Asset) -> bool {
    dialog::no_yes(
        format!(
            "The partner kit files of Doubles Training Modpack {} are missing or out of date on this SD card ({}).\n\n\
            Do you want to download and install them?",
            release.tag,
            megabytes(kits.size)
        ),
        false,
    )
}

fn get_current_version() -> Result<String> {
    let config = TrainingModpackConfig::load_or_create();
    match config {
        Ok(c) => {
            info!("Config file found and parsed. Loading...");
            Ok(c.update.last_update_version)
        }
        Err(e) => {
            // Some other error, re-raise it
            Err(e)
        }
    }
}

/// What this launch's check did, for `update_check.log` (one line, replaced each launch).
fn log_result(line: String) {
    info!("Update check: {}", line);
    let _ = fs::write(LOG_PATH, format!("{line}\n"));
}

fn declined() {
    dialog::dialog_ok(
        "This update has been declined.\n\n\
        To stop checking for updates, set Auto-Update to Disabled \
        in the Doubles Training Modpack menu."
            .to_string(),
    );
}

pub fn perform_version_check() {
    let build = match RELEASE_TAG.and_then(|t| Version::parse(t).map(|v| (t, v))) {
        Some(b) if !TEST_BUILD => b,
        _ => {
            log_result(format!(
                "build={} test_features={} result=off (not a release build)",
                RELEASE_TAG.unwrap_or("none"),
                TEST_BUILD
            ));
            return;
        }
    };
    let (current_tag, current) = build;
    let update_policy = get_update_policy();
    let beta = match update_policy {
        UpdatePolicy::STABLE => false,
        UpdatePolicy::BETA => true,
        _ => {
            log_result(format!("build={current_tag} policy={update_policy} result=off (Auto-Update disabled)"));
            return;
        }
    };
    let source = if TEST_SOURCE { format!(" source={RELEASES_URL}") } else { String::new() };
    let release = match get_release(beta) {
        Ok(r) => r,
        Err(e) => {
            log_result(format!("build={current_tag} policy={update_policy}{source} result=error ({e})"));
            return;
        }
    };
    let kits = kits_needed(&release);
    let kits_state = match (&release.kits, kits) {
        (None, _) => "none",
        (Some(_), None) => "installed",
        (Some(_), Some(_)) => "new",
    };
    let head = format!("build={current_tag} policy={update_policy}{source} latest={} kits={kits_state}", release.tag);
    let plugin = if release.version > current {
        if fs::metadata(PLUGIN_PATH).is_err() {
            // The mod isn't installed under its release name; replacing another file would leave two copies.
            log_result(format!("{head} result=not offered ({PLUGIN_PATH} not found)"));
            return;
        }
        if !user_wants_to_install(&release, current_tag, kits) {
            log_result(format!("{head} result=declined"));
            declined();
            return;
        }
        Some(&release.plugin)
    } else {
        // This build's own release (or an older one): only its kits can be missing.
        match kits {
            Some(k) if release.version == current => {
                if !user_wants_kits(&release, k) {
                    log_result(format!("{head} result=kits declined"));
                    declined();
                    return;
                }
                None
            }
            _ => {
                log_result(format!("{head} result=up to date"));
                return;
            }
        }
    };
    match install(plugin, kits) {
        Ok(placed) => {
            let what = match plugin {
                Some(p) => format!("installed sha256={}", p.sha256),
                None => "kits installed".to_string(),
            };
            let kits_part = match kits {
                Some(k) => format!(" kits_sha256={} kit_files={placed}", k.sha256),
                None => String::new(),
            };
            log_result(format!("{head} result={what}{kits_part}"));
            dialog::dialog_ok(match plugin {
                Some(_) => format!(
                    "The Doubles Training Modpack has been updated to {}.\n\n\
                    Your game will now restart.",
                    release.tag
                ),
                None => format!(
                    "The partner kit files of {} are installed.\n\n\
                    Your game will now restart.",
                    release.tag
                ),
            });
            info!("Finished. Restarting...");
            unsafe {
                skyline::nn::oe::RequestToRelaunchApplication();
            }
        }
        Err(e) => {
            log_result(format!("{head} result=install failed ({e})"));
            dialog::dialog_ok(format!(
                "The update to {} could not be installed:\n{}\n\n\
                The current version stays installed.",
                release.tag, e
            ));
        }
    }
}
