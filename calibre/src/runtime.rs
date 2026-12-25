use serde::{Deserialize, Serialize};
use std::path::{Path, PathBuf};
use thiserror::Error;

const RELEASES_API: &str =
    "https://api.github.com/repos/CodersCreative/calibre-lang/releases?per_page=100";
const ASSET_PREFIX: &str = "calibre-runtime-";
const METADATA_FILE: &str = "runtime.json";

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Version {
    pub major: u64,
    pub minor: u64,
    pub patch: u64,
}

impl Version {
    pub fn parse(input: &str) -> Option<Self> {
        let input = input.trim().trim_start_matches('v');
        let mut parts = input.split('.');

        fn parse_component(component: &str) -> Option<u64> {
            let digits: String = component
                .chars()
                .take_while(|c| c.is_ascii_digit())
                .collect();

            if digits.is_empty() {
                None
            } else {
                digits.parse().ok()
            }
        }

        let version = Self {
            major: parse_component(parts.next()?)?,
            minor: parse_component(parts.next()?)?,
            patch: parse_component(parts.next()?)?,
        };

        Some(version)
    }

    pub fn distance(self, other: Self) -> u64 {
        self.major
            .abs_diff(other.major)
            .saturating_add(self.minor.abs_diff(other.minor))
            .saturating_add(self.patch.abs_diff(other.patch))
    }
}

impl std::fmt::Display for Version {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}.{}.{}", self.major, self.minor, self.patch)
    }
}

#[derive(Debug, Error)]
pub enum RuntimeError {
    #[error("no calibre cache directory available")]
    NoCacheDir,
    #[error("failed to determine host target triple: {0}")]
    HostTriple(String),
    #[error("github api request failed: {0}")]
    Http(#[from] ureq::Error),
    #[error("failed to parse github releases response: {0}")]
    Json(#[from] serde_json::Error),
    #[error("no calibre-runtime release asset found for target '{0}'")]
    NoAsset(String),
    #[error("io error: {0}")]
    Io(#[from] std::io::Error),
    #[error("failed to extract runtime archive: {0}")]
    Extract(String),
    #[error("downloaded archive contained no calibre-runtime library for '{0}'")]
    EmptyArchive(String),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RuntimeOrigin {
    Cached,
    Downloaded,
}

#[derive(Debug)]
#[allow(unused)]
pub struct DiscoveredRuntime {
    pub version: String,
    pub tag_name: String,
    pub directory: PathBuf,
    pub origin: RuntimeOrigin,
}

impl DiscoveredRuntime {
    pub fn new(
        target_triple: Option<&str>,
        desired_version: Option<&str>,
    ) -> Result<DiscoveredRuntime, RuntimeError> {
        let target = match target_triple {
            Some(t) => t.to_string(),
            None => host_triple()?,
        };

        let desired = desired_version.unwrap_or(env!("CARGO_PKG_VERSION"));

        let desired = Version::parse(desired).ok_or_else(|| {
            RuntimeError::HostTriple(format!("unparseable desired version '{desired}'"))
        })?;

        let cache_root = runtime_cache_root(&target)?;
        let cached = find_cached(&cache_root, desired);

        Self::resolve(cached, desired, || {
            SelectedRelease::new(&target, desired)?.download(&target)
        })
    }

    pub fn resolve(
        mut cached: Option<DiscoveredRuntime>,
        desired: Version,
        refresh: impl FnOnce() -> Result<DiscoveredRuntime, RuntimeError>,
    ) -> Result<DiscoveredRuntime, RuntimeError> {
        if cached
            .as_ref()
            .is_some_and(|runtime| Version::parse(&runtime.version).is_some_and(|x| x == desired))
            && let Some(cached) = cached.take()
        {
            return Ok(cached);
        }

        match refresh() {
            Ok(runtime) if Version::parse(&runtime.version).is_some_and(|x| x == desired) => {
                Ok(runtime)
            }
            Ok(runtime) => match cached {
                Some(cached) => {
                    eprintln!(
                        "downloaded calibre-runtime version {} does not match {}; using version {} as fallback",
                        runtime.version, desired, cached.version
                    );
                    Ok(cached)
                }
                None => Ok(runtime),
            },
            Err(error) => match cached {
                Some(runtime) => {
                    eprintln!(
                        "calibre-runtime update failed ({error}); using version {} as fallback",
                        runtime.version
                    );
                    Ok(runtime)
                }
                None => Err(error),
            },
        }
    }

    pub fn static_lib_path(&self) -> Option<PathBuf> {
        static_lib_in(&self.directory)
    }

    pub fn matches_version(&self, version: &str) -> bool {
        matches!(
            (Version::parse(&self.version), Version::parse(version)),
            (Some(runtime), Some(expected)) if runtime == expected
        )
    }
}

fn runtime_cache_root(target: &str) -> Result<PathBuf, RuntimeError> {
    let base = calibre_frontend::paths::get_cache_dir().ok_or(RuntimeError::NoCacheDir)?;
    Ok(base.join("runtime").join(target))
}

fn find_cached(cache_root: &Path, desired: Version) -> Option<DiscoveredRuntime> {
    let entries = std::fs::read_dir(cache_root).ok()?;

    let mut best: Option<(u64, Version, PathBuf)> = None;
    for entry in entries.flatten() {
        let path = entry.path();

        if !path.is_dir() {
            continue;
        }

        let Some(name) = path.file_name().and_then(|n| n.to_str()) else {
            continue;
        };

        let Some(version) = Version::parse(name) else {
            continue;
        };

        if lib_in(&path).is_none() {
            continue;
        }

        let distance = version.distance(desired);

        let better = match &best {
            None => true,
            Some((d, v, _)) => (distance, std::cmp::Reverse(version)) < (*d, std::cmp::Reverse(*v)),
        };

        if better {
            best = Some((distance, version, path));
        }
    }

    best.map(|(_, version, path)| DiscoveredRuntime {
        version: version.to_string(),
        tag_name: format!("v{}", version),
        directory: path,
        origin: RuntimeOrigin::Cached,
    })
}

#[derive(Debug, Deserialize)]
struct Release {
    tag_name: String,
    draft: bool,
    assets: Vec<ReleaseAsset>,
}

impl Release {
    pub fn fetch() -> Result<Vec<Release>, RuntimeError> {
        let response = ureq::get(RELEASES_API)
            .header("User-Agent", concat!("calibre/", env!("CARGO_PKG_VERSION")))
            .header("Accept", "application/vnd.github+json")
            .call()?;

        let body = response.into_body().read_to_vec()?;
        Ok(serde_json::from_slice(&body)?)
    }
}

#[derive(Debug, Deserialize)]
struct ReleaseAsset {
    name: String,
    browser_download_url: String,
    digest: Option<String>,
}

impl ReleaseAsset {
    pub fn download(&self, dest: &Path) -> Result<(), RuntimeError> {
        eprintln!("Downloading {}", self.name);

        let response = ureq::get(&self.browser_download_url)
            .header("User-Agent", concat!("calibre/", env!("CARGO_PKG_VERSION")))
            .call()?;

        let mut reader = response.into_body().into_reader();
        let mut file = std::fs::File::create(dest)?;
        std::io::copy(&mut reader, &mut file)?;

        Ok(())
    }
}

struct SelectedRelease {
    tag_name: String,
    version: Version,
    asset: ReleaseAsset,
}

impl SelectedRelease {
    pub fn new(target: &str, desired: Version) -> Result<SelectedRelease, RuntimeError> {
        let releases = Release::fetch()?;

        let mut best: Option<(u64, Version, SelectedRelease)> = None;
        for release in releases {
            if release.draft {
                continue;
            }

            let Some(version) = Version::parse(&release.tag_name) else {
                continue;
            };

            let Some(asset) = release.assets.iter().find(|a| {
                a.name
                    .starts_with(&format!("{ASSET_PREFIX}{version}-{target}."))
            }) else {
                continue;
            };

            let distance = version.distance(desired);

            let candidate = SelectedRelease {
                tag_name: release.tag_name.clone(),
                version,
                asset: ReleaseAsset {
                    name: asset.name.clone(),
                    browser_download_url: asset.browser_download_url.clone(),
                    digest: asset.digest.clone(),
                },
            };

            let better = match &best {
                None => true,
                Some((d, v, _)) => {
                    (distance, std::cmp::Reverse(version)) < (*d, std::cmp::Reverse(*v))
                }
            };

            if better {
                best = Some((distance, version, candidate));
            }
        }

        best.map(|(_, _, selected)| selected)
            .ok_or_else(|| RuntimeError::NoAsset(target.to_string()))
    }

    fn download(self, target: &str) -> Result<DiscoveredRuntime, RuntimeError> {
        let cache_root = runtime_cache_root(target)?;
        let version_dir = cache_root.join(self.version.to_string());
        let staging_dir = cache_root.join(format!(".staging-{}", self.version));

        if version_dir.exists() && lib_in(&version_dir).is_some() {
            return Ok(DiscoveredRuntime {
                version: self.version.to_string(),
                tag_name: self.tag_name,
                directory: version_dir,
                origin: RuntimeOrigin::Cached,
            });
        }

        let _ = std::fs::remove_dir_all(&staging_dir);
        std::fs::create_dir_all(&staging_dir)?;

        let result = (|| -> Result<(), RuntimeError> {
            let archive_path = staging_dir.join(&self.asset.name);

            self.asset.download(&archive_path)?;
            extract_archive(&archive_path, &staging_dir)?;

            std::fs::remove_file(&archive_path)?;
            Ok(())
        })();

        if let Err(e) = result {
            let _ = std::fs::remove_dir_all(&staging_dir);
            return Err(e);
        }

        let payload = single_payload_dir(&staging_dir)
            .ok_or_else(|| RuntimeError::EmptyArchive(target.to_string()))?;

        std::fs::rename(&payload, &version_dir)?;
        let _ = std::fs::remove_dir_all(&staging_dir);
        RuntimeMetadata::from(&self).save(&version_dir)?;

        Ok(DiscoveredRuntime {
            version: self.version.to_string(),
            tag_name: self.tag_name,
            directory: version_dir,
            origin: RuntimeOrigin::Downloaded,
        })
    }
}

fn extract_archive(archive_path: &Path, dest: &Path) -> Result<(), RuntimeError> {
    let name = archive_path
        .file_name()
        .and_then(|n| n.to_str())
        .unwrap_or_default();

    if name.ends_with(".tar.gz") {
        extract_tar_gz(archive_path, dest)
    } else if name.ends_with(".zip") {
        extract_zip(archive_path, dest)
    } else {
        Err(RuntimeError::Extract(format!(
            "unsupported archive format: {name}"
        )))
    }
}

fn extract_tar_gz(archive_path: &Path, dest: &Path) -> Result<(), RuntimeError> {
    let file = std::fs::File::open(archive_path)?;
    let decoder = flate2::read::GzDecoder::new(file);
    let mut archive = tar::Archive::new(decoder);

    archive
        .unpack(dest)
        .map_err(|e| RuntimeError::Extract(e.to_string()))
}

fn extract_zip(archive_path: &Path, dest: &Path) -> Result<(), RuntimeError> {
    let file = std::fs::File::open(archive_path)?;
    let mut archive =
        zip::ZipArchive::new(file).map_err(|e| RuntimeError::Extract(e.to_string()))?;

    for i in 0..archive.len() {
        let mut entry = archive
            .by_index(i)
            .map_err(|e| RuntimeError::Extract(e.to_string()))?;

        let Some(rel) = entry.enclosed_name() else {
            continue;
        };

        let out_path = dest.join(rel);

        if entry.is_dir() {
            std::fs::create_dir_all(&out_path)?;
        } else {
            if let Some(parent) = out_path.parent() {
                std::fs::create_dir_all(parent)?;
            }

            let mut out = std::fs::File::create(&out_path)?;
            std::io::copy(&mut entry, &mut out)?;
        }
    }
    Ok(())
}

fn single_payload_dir(dir: &Path) -> Option<PathBuf> {
    let mut dirs = std::fs::read_dir(dir)
        .ok()?
        .flatten()
        .map(|e| e.path())
        .filter(|p| p.is_dir());

    let first = dirs.next()?;

    if dirs.next().is_some() {
        return None;
    }

    Some(first)
}

#[derive(Serialize)]
struct RuntimeMetadata {
    version: String,
    tag_name: String,
    asset_name: String,
    download_url: String,
    sha256: Option<String>,
}

impl From<&SelectedRelease> for RuntimeMetadata {
    fn from(value: &SelectedRelease) -> Self {
        RuntimeMetadata {
            version: value.version.to_string(),
            tag_name: value.tag_name.clone(),
            asset_name: value.asset.name.clone(),
            download_url: value.asset.browser_download_url.clone(),
            sha256: value
                .asset
                .digest
                .as_deref()
                .and_then(|d| d.strip_prefix("sha256:"))
                .map(|s| s.to_string()),
        }
    }
}

impl RuntimeMetadata {
    pub fn save(&self, dir: &Path) -> Result<(), RuntimeError> {
        let json = serde_json::to_string_pretty(self)?;
        std::fs::write(dir.join(METADATA_FILE), json)?;

        Ok(())
    }
}

const STATIC_CANDIDATES: &[&str] = &["libcalibre_runtime.a", "calibre_runtime.lib"];
const SHARED_CANDIDATES: &[&str] = &[
    "libcalibre_runtime.so",
    "libcalibre_runtime.dylib",
    "calibre_runtime.dll",
];

fn lib_in(dir: &Path) -> Option<PathBuf> {
    static_lib_in(dir).or_else(|| {
        SHARED_CANDIDATES
            .iter()
            .map(|name| dir.join(name))
            .find(|p| p.is_file())
    })
}

pub(crate) fn static_lib_in(dir: &Path) -> Option<PathBuf> {
    STATIC_CANDIDATES
        .iter()
        .map(|name| dir.join(name))
        .find(|p| p.is_file())
}

pub fn host_triple() -> Result<String, RuntimeError> {
    let output = std::process::Command::new("rustc")
        .arg("-vV")
        .output()
        .map_err(|e| RuntimeError::HostTriple(e.to_string()))?;

    if !output.status.success() {
        return Err(RuntimeError::HostTriple(
            String::from_utf8_lossy(&output.stderr).trim().to_string(),
        ));
    }

    let stdout = String::from_utf8_lossy(&output.stdout);

    stdout
        .lines()
        .find_map(|line| line.strip_prefix("host: "))
        .map(|s| s.trim().to_string())
        .ok_or_else(|| RuntimeError::HostTriple("missing 'host:' field".to_string()))
}
