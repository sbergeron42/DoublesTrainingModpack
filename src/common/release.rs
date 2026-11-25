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
//! Each launch writes what the check did to `sd:/ultimate/TrainingModpack/update_check.log`.
use std::fs;

use anyhow::{anyhow, bail, Result};
use serde_json::Value;

use crate::common::dialog;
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

const RELEASES_URL: &str = "https://api.github.com/repos/sbergeron42/DoublesTrainingModpack/releases?per_page=30";
const USER_AGENT: &str = "DoublesTrainingModpack";
const ASSET_NAME: &str = "libdubs_training_modpack.nro";
const PLUGIN_PATH: &str =
    "sd:/atmosphere/contents/01006A800016E000/romfs/skyline/plugins/libdubs_training_modpack.nro";
const UPDATE_DIR: &str = "sd:/ultimate/TrainingModpack/update";
const DOWNLOAD_PATH: &str = "sd:/ultimate/TrainingModpack/update/libdubs_training_modpack.nro.download";
const PREVIOUS_PATH: &str = "sd:/ultimate/TrainingModpack/update/libdubs_training_modpack.nro.previous";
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
    feature = "outside_training_mode",
    feature = "layout_arc_from_file",
));

/// `v1.2.3` or `v1.2.3-beta.1`. A release sorts after its own pre-releases.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Version {
    numbers: (u32, u32, u32),
    is_release: bool,
    pre: String,
}

impl Version {
    pub fn parse(tag: &str) -> Option<Version> {
        let tag = tag.trim();
        let tag = tag.strip_prefix('v').or_else(|| tag.strip_prefix('V')).unwrap_or(tag);
        let (core, pre) = match tag.split_once('-') {
            Some((c, p)) => (c, p.to_string()),
            None => (tag, String::new()),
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
            pre,
        })
    }
}

#[derive(Debug)]
pub struct Release {
    pub tag: String,
    pub version: Version,
    pub url: String,
    pub size: usize,
    pub sha256: String,
}

impl Release {
    /// Downloads the plugin, checks it, puts it in place of this one and restarts the game.
    pub fn install(self: &Release) -> Result<()> {
        info!("Downloading {} from {}", self.tag, &self.url);
        let response = minreq::get(&self.url)
            .with_header("User-Agent", USER_AGENT)
            .with_header("Accept", "application/octet-stream")
            .with_timeout(120)
            .send()?;
        if response.status_code != 200 {
            bail!("download answered HTTP {}", response.status_code);
        }
        let bytes = response.into_bytes();
        check_download(&bytes, self.size, &self.sha256)?;

        fs::create_dir_all(UPDATE_DIR)?;
        fs::write(DOWNLOAD_PATH, &bytes)?;
        // What reached the SD card, not just what was received.
        check_download(&fs::read(DOWNLOAD_PATH)?, self.size, &self.sha256)
            .map_err(|e| anyhow!("the written file differs: {e}"))?;
        fs::copy(PLUGIN_PATH, PREVIOUS_PATH)?;
        if fs::rename(DOWNLOAD_PATH, PLUGIN_PATH).is_err() {
            fs::remove_file(PLUGIN_PATH)?;
            if let Err(e) = fs::rename(DOWNLOAD_PATH, PLUGIN_PATH) {
                // Never leave the plugin folder without the mod.
                let _ = fs::copy(PREVIOUS_PATH, PLUGIN_PATH);
                bail!("could not move the download into place: {e}");
            }
        }
        let placed = fs::read(PLUGIN_PATH)?;
        if let Err(e) = check_download(&placed, self.size, &self.sha256) {
            let _ = fs::copy(PREVIOUS_PATH, PLUGIN_PATH);
            bail!("the installed plugin differs, the previous one is back: {e}");
        }
        Ok(())
    }
}

fn check_download(bytes: &[u8], size: usize, sha256: &str) -> Result<()> {
    if bytes.len() != size {
        bail!("{} bytes, the release lists {}", bytes.len(), size);
    }
    let got = sha256_hex(bytes);
    if !got.eq_ignore_ascii_case(sha256) {
        bail!("SHA-256 {got}, the release lists {sha256}");
    }
    if bytes.get(0x10..0x14) != Some(b"NRO0".as_slice()) {
        bail!("not an NRO");
    }
    Ok(())
}

fn get_update_policy() -> UpdatePolicy {
    read_with(&MENU, |m| m.update_policy)
}

/// The newest published release with the plugin asset (pre-releases only when `beta`).
fn get_release(beta: bool) -> Result<Release> {
    let response = minreq::get(RELEASES_URL)
        .with_header("User-Agent", USER_AGENT)
        .with_header("Accept", "application/vnd.github+json")
        .with_timeout(20)
        .send()?;
    if response.status_code != 200 {
        bail!("GitHub answered HTTP {}", response.status_code);
    }
    let json: Vec<Value> = serde_json::from_str(response.as_str()?)?;
    newest_release(&json, beta).ok_or_else(|| anyhow!("no release with {ASSET_NAME} found"))
}

pub fn newest_release(json: &[Value], beta: bool) -> Option<Release> {
    json.iter()
        .filter(|r| !r["draft"].as_bool().unwrap_or(true))
        .filter(|r| beta || !r["prerelease"].as_bool().unwrap_or(true))
        .filter_map(|r| {
            let tag = r["tag_name"].as_str()?;
            let version = Version::parse(tag)?;
            let asset = r["assets"]
                .as_array()?
                .iter()
                .find(|a| a["name"].as_str() == Some(ASSET_NAME))?;
            let sha256 = asset["digest"].as_str()?.strip_prefix("sha256:")?;
            Some(Release {
                tag: tag.to_string(),
                version,
                url: asset["url"].as_str()?.to_string(),
                size: asset["size"].as_u64()? as usize,
                sha256: sha256.to_string(),
            })
        })
        .max_by(|a, b| a.version.cmp(&b.version))
}

fn user_wants_to_install(release: &Release, current: &str) -> bool {
    dialog::no_yes(
        format!(
            "Doubles Training Modpack {} is available.\n\
            You have {}.\n\n\
            Do you want to download and install it?",
            release.tag, current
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
    let release = match get_release(beta) {
        Ok(r) => r,
        Err(e) => {
            log_result(format!("build={current_tag} policy={update_policy} result=error ({e})"));
            return;
        }
    };
    let head = format!("build={current_tag} policy={update_policy} latest={}", release.tag);
    if release.version <= current {
        log_result(format!("{head} result=up to date"));
        return;
    }
    if fs::metadata(PLUGIN_PATH).is_err() {
        // The mod isn't installed under its release name; replacing another file would leave two copies.
        log_result(format!("{head} result=not offered ({PLUGIN_PATH} not found)"));
        return;
    }
    if !user_wants_to_install(&release, current_tag) {
        log_result(format!("{head} result=declined"));
        dialog::dialog_ok(
            "This update has been declined.\n\n\
            To stop checking for updates, set Auto-Update to Disabled \
            in the Doubles Training Modpack menu."
                .to_string(),
        );
        return;
    }
    match release.install() {
        Ok(()) => {
            log_result(format!("{head} result=installed sha256={}", release.sha256));
            dialog::dialog_ok(format!(
                "The Doubles Training Modpack has been updated to {}.\n\n\
                Your game will now restart.",
                release.tag
            ));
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

/// SHA-256 (FIPS 180-4) as lowercase hex.
pub fn sha256_hex(data: &[u8]) -> String {
    const K: [u32; 64] = [
        0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5, 0xd807aa98,
        0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786,
        0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8,
        0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13,
        0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819,
        0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a,
        0x5b9cca4f, 0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7,
        0xc67178f2,
    ];
    let mut h: [u32; 8] = [
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19,
    ];
    let mut msg = data.to_vec();
    let bit_len = (data.len() as u64).wrapping_mul(8);
    msg.push(0x80);
    while msg.len() % 64 != 56 {
        msg.push(0);
    }
    msg.extend_from_slice(&bit_len.to_be_bytes());
    let mut w = [0u32; 64];
    for chunk in msg.chunks_exact(64) {
        for (i, word) in chunk.chunks_exact(4).enumerate() {
            w[i] = u32::from_be_bytes([word[0], word[1], word[2], word[3]]);
        }
        for i in 16..64 {
            let s0 = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
            let s1 = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16].wrapping_add(s0).wrapping_add(w[i - 7]).wrapping_add(s1);
        }
        let [mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut hh] = h;
        for i in 0..64 {
            let s1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
            let ch = (e & f) ^ (!e & g);
            let t1 = hh.wrapping_add(s1).wrapping_add(ch).wrapping_add(K[i]).wrapping_add(w[i]);
            let s0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
            let maj = (a & b) ^ (a & c) ^ (b & c);
            let t2 = s0.wrapping_add(maj);
            hh = g;
            g = f;
            f = e;
            e = d.wrapping_add(t1);
            d = c;
            c = b;
            b = a;
            a = t1.wrapping_add(t2);
        }
        for (x, y) in h.iter_mut().zip([a, b, c, d, e, f, g, hh]) {
            *x = x.wrapping_add(y);
        }
    }
    h.iter().map(|x| format!("{x:08x}")).collect()
}
