use crate::{CalibreEngine, CalibreError, PackagedProgramBlob};
use calibre_frontend::config::ProjectContext;
use calibre_lir::environment::{LirEnvironment, LirRegistry};
use calibre_mir::{environment::MiddleEnvironment, manifest::Manifest};
use calibre_parser::Parser;
use serde::{Deserialize, Serialize};
use serde_json::Value as JsonValue;
use std::{
    collections::HashSet,
    fs::{self, File},
    io::{self, Read, Write},
    path::{Component, Path, PathBuf},
};
use zip::{CompressionMethod, ZipArchive, ZipWriter, write::SimpleFileOptions};

const JSON_MANIFEST_PATH: &str = "manifest.json";
const BINARY_MANIFEST_PATH: &str = "manifest.bin";

#[derive(Debug, Serialize, Deserialize)]
struct PackageArchiveManifest {
    calibre_version: String,
    package: PackagedProgramBlob,
    #[serde(with = "json_bindings")]
    bindings: Vec<JsonValue>,
    assets: Vec<NativeAssetManifest>,
}

mod json_bindings {
    use serde::{Deserialize, Deserializer, Serialize, Serializer, de::Error, ser::Error as _};
    use serde_json::Value;

    pub fn serialize<S>(bindings: &Vec<Value>, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        if serializer.is_human_readable() {
            bindings.serialize(serializer)
        } else {
            serde_json::to_string(bindings)
                .map_err(S::Error::custom)?
                .serialize(serializer)
        }
    }

    pub fn deserialize<'de, D>(deserializer: D) -> Result<Vec<Value>, D::Error>
    where
        D: Deserializer<'de>,
    {
        if deserializer.is_human_readable() {
            Vec::<Value>::deserialize(deserializer)
        } else {
            let json = String::deserialize(deserializer)?;
            serde_json::from_str(&json).map_err(D::Error::custom)
        }
    }
}

#[derive(Clone, Debug, Serialize, Deserialize)]
struct NativeAssetManifest {
    binding_name: String,
    target: String,
    kind: String,
    path: String,
}

pub trait CalibrePackaging {
    fn package_root(&self) -> Result<PathBuf, CalibreError>;

    fn try_load_packaged_program(
        &self,
        path: impl AsRef<Path>,
    ) -> Result<Option<PackagedProgramBlob>, CalibreError>;

    fn package(
        &self,
        path: impl AsRef<Path>,
        manifest: Manifest,
        program: LirRegistry,
        readable: bool,
    ) -> Result<(), CalibreError>;

    fn compile_and_package(
        &self,
        source: String,
        output_path: PathBuf,
        include_tests: bool,
        readable: bool,
    ) -> Result<(), CalibreError>;
}

impl CalibrePackaging for CalibreEngine {
    fn package_root(&self) -> Result<PathBuf, CalibreError> {
        if let Some(path) = &self.cache_dir {
            return Ok(path.clone());
        }

        if let Some(path) = &self.source_path
            && let Some(project) = ProjectContext::load(path).map_err(CalibreError::invalid_data)?
        {
            return Ok(project.root.join("target").join("calibre").join("packages"));
        }

        Ok(std::env::current_dir()?
            .join("target")
            .join("calibre")
            .join("packages"))
    }

    fn package(
        &self,
        path: impl AsRef<Path>,
        manifest: Manifest,
        program: LirRegistry,
        readable: bool,
    ) -> Result<(), CalibreError> {
        let assets = if self.build_script_bindings.is_empty() {
            Vec::new()
        } else {
            let source_path = self
                .source_path
                .as_deref()
                .ok_or(CalibreError::MissingPackageRoot)?;

            let project = ProjectContext::load(source_path)
                .map_err(CalibreError::invalid_data)?
                .ok_or(CalibreError::MissingPackageRoot)?;

            collect_native_assets(&project.root, &self.build_script_bindings)?
        };

        let manifest = PackageArchiveManifest {
            calibre_version: env!("CARGO_PKG_VERSION").to_owned(),
            package: PackagedProgramBlob { manifest, program },
            bindings: self.build_script_bindings.clone(),
            assets: assets.iter().map(|(entry, _)| entry.clone()).collect(),
        };

        write_package_archive(path.as_ref(), &manifest, &assets, readable)
    }

    fn try_load_packaged_program(
        &self,
        path: impl AsRef<Path>,
    ) -> Result<Option<PackagedProgramBlob>, CalibreError> {
        let path_ref = path.as_ref();

        let file = match File::open(path_ref) {
            Ok(file) => file,
            Err(err) if err.kind() == io::ErrorKind::NotFound => return Ok(None),
            Err(err) => return Err(CalibreError::Io(err)),
        };

        read_package_archive(file).map(|archive| Some(archive.package))
    }

    fn compile_and_package(
        &self,
        source: String,
        output_path: PathBuf,
        _include_tests: bool,
        readable: bool,
    ) -> Result<(), CalibreError> {
        let full_source = self.compose_source(&source);
        let path = self
            .source_path
            .clone()
            .unwrap_or_else(|| PathBuf::from("<embedded>"));

        let mut parser = Parser::default();
        parser.set_source_path(Some(path.clone()));

        let ast = parser.produce_ast(&full_source);
        if !parser.errors.is_empty() {
            return Err(CalibreError::Parse {
                path,
                contents: full_source,
                errors: parser.errors,
            });
        }

        let (mut env, _scope, mut mir) = if let Some(metadata) = &self.package_metadata {
            MiddleEnvironment::new_and_evaluate_with_package(
                ast.clone(),
                path.clone(),
                Some(metadata.clone()),
                self.included.iter().map(|x| x.manifest.clone()).collect(),
                self.no_std,
                self.type_check,
            )
        } else {
            return Err(CalibreError::MissingPackageRoot);
        };

        let mir_errors = env.context.take_errors();
        if !mir_errors.is_empty() {
            return Err(CalibreError::Middle {
                path,
                ast_artifacts: Some(Box::new(ast)),
                contents: full_source,
                error: Box::new(calibre_mir::errors::MiddleErr::Multiple(mir_errors)),
            });
        }

        mir.inline_calls(20);

        let mut lir = LirEnvironment::lower(&env, mir);

        for registry in &self.included {
            lir.append(registry.program.clone());
        }

        self.package(output_path, Manifest::from(&env), lir, readable)
    }
}

fn collect_native_assets(
    project_root: &Path,
    bindings: &[JsonValue],
) -> Result<Vec<(NativeAssetManifest, Vec<u8>)>, CalibreError> {
    let mut assets = Vec::new();
    for (index, binding) in bindings.iter().enumerate() {
        let name = binding
            .get("name")
            .and_then(JsonValue::as_str)
            .ok_or_else(|| {
                CalibreError::invalid_build_data("unknown", "missing string field `name`")
            })?;

        let target = binding
            .get("selected_target")
            .and_then(JsonValue::as_object)
            .ok_or_else(|| CalibreError::invalid_build_data(name, "missing selected_target"))?;

        let target_name = target
            .get("triple")
            .and_then(JsonValue::as_str)
            .ok_or_else(|| CalibreError::invalid_build_data(name, "missing target triple"))?
            .to_owned();

        for kind in ["dynamic", "static"] {
            let Some(recipe) = target.get(kind).filter(|recipe| recipe.is_object()) else {
                continue;
            };

            let artifact = recipe
                .get("artifact")
                .and_then(JsonValue::as_str)
                .ok_or_else(|| CalibreError::invalid_build_data(name, "missing artifact path"))?;

            let artifact_path = project_root.join(artifact);

            let bytes = fs::read(&artifact_path).map_err(|error| {
                io::Error::new(
                    error.kind(),
                    format!(
                        "native {kind} artifact for binding `{name}` is unavailable at {}: {error}",
                        artifact_path.display()
                    ),
                )
            })?;

            let filename = artifact_path
                .file_name()
                .and_then(|name| name.to_str())
                .filter(|name| !name.is_empty() && *name != "." && *name != "..")
                .ok_or_else(|| {
                    CalibreError::invalid_build_data(name, "artifact filename is invalid")
                })?;

            let entry = NativeAssetManifest {
                binding_name: name.to_owned(),
                target: target_name.clone(),
                kind: kind.to_owned(),
                path: format!("native/{index}/{kind}/{filename}"),
            };

            validate_archive_path(&entry.path)?;
            assets.push((entry, bytes));
        }
    }
    Ok(assets)
}

fn write_package_archive(
    path: &Path,
    manifest: &PackageArchiveManifest,
    assets: &[(NativeAssetManifest, Vec<u8>)],
    readable: bool,
) -> Result<(), CalibreError> {
    let file = File::create(path)?;
    let mut archive = ZipWriter::new(file);
    let options = SimpleFileOptions::default().compression_method(CompressionMethod::Deflated);

    let (manifest_path, manifest_bytes) = if readable {
        (
            JSON_MANIFEST_PATH,
            serde_json::to_vec_pretty(manifest).map_err(CalibreError::invalid_data)?,
        )
    } else {
        (
            BINARY_MANIFEST_PATH,
            bincode_next::serde::encode_to_vec(manifest, bincode_next::config::standard())
                .map_err(CalibreError::invalid_data)?,
        )
    };

    archive
        .start_file(manifest_path, options)
        .map_err(CalibreError::invalid_data)?;

    archive.write_all(&manifest_bytes)?;

    let mut asset_paths = HashSet::new();
    for (asset, bytes) in assets {
        validate_archive_path(&asset.path)?;
        if !asset_paths.insert(asset.path.as_str()) {
            return Err(CalibreError::invalid_data("duplicate native asset path"));
        }

        archive
            .start_file(&asset.path, options)
            .map_err(CalibreError::invalid_data)?;

        archive.write_all(bytes)?;
    }

    archive.finish().map_err(CalibreError::invalid_data)?;
    Ok(())
}

fn read_package_archive(file: File) -> Result<PackageArchiveManifest, CalibreError> {
    let mut archive = ZipArchive::new(file).map_err(CalibreError::invalid_data)?;
    let mut entry_names = HashSet::new();

    for index in 0..archive.len() {
        let entry = archive
            .by_index(index)
            .map_err(CalibreError::invalid_data)?;

        let name = entry.name().to_owned();
        validate_archive_path(&name)?;

        if !matches!(name.as_str(), JSON_MANIFEST_PATH | BINARY_MANIFEST_PATH)
            && !name.starts_with("native/")
        {
            return Err(CalibreError::invalid_data(
                "entry is outside the package namespace",
            ));
        }

        if !entry_names.insert(name) {
            return Err(CalibreError::invalid_data("duplicate archive entry"));
        }
    }

    let json_manifest = entry_names.contains(JSON_MANIFEST_PATH);
    let binary_manifest = entry_names.contains(BINARY_MANIFEST_PATH);

    if json_manifest == binary_manifest {
        return Err(CalibreError::invalid_data(
            "archive must contain exactly one manifest",
        ));
    }

    let manifest_path = if json_manifest {
        JSON_MANIFEST_PATH
    } else {
        BINARY_MANIFEST_PATH
    };

    let mut manifest_entry = archive
        .by_name(manifest_path)
        .map_err(CalibreError::invalid_data)?;

    let mut manifest_bytes = Vec::new();
    manifest_entry.read_to_end(&mut manifest_bytes)?;
    drop(manifest_entry);

    let manifest = if json_manifest {
        serde_json::from_slice::<PackageArchiveManifest>(&manifest_bytes)
            .map_err(CalibreError::invalid_data)?
    } else {
        let (manifest, consumed) = bincode_next::serde::decode_from_slice::<
            PackageArchiveManifest,
            _,
        >(&manifest_bytes, bincode_next::config::standard())
        .map_err(CalibreError::invalid_data)?;

        if consumed != manifest_bytes.len() {
            return Err(CalibreError::invalid_data(
                "binary package manifest has trailing data",
            ));
        }

        manifest
    };

    if manifest.calibre_version != env!("CARGO_PKG_VERSION") {
        return Err(CalibreError::invalid_data(format!(
            "package was created by calibre {}, but this binary is {}",
            manifest.calibre_version,
            env!("CARGO_PKG_VERSION")
        )));
    }

    let binding_names = manifest
        .bindings
        .iter()
        .filter_map(|binding| binding.get("name").and_then(JsonValue::as_str))
        .collect::<HashSet<_>>();

    if binding_names.len() != manifest.bindings.len() {
        return Err(CalibreError::invalid_data(
            "binding metadata is missing a name",
        ));
    }

    let mut referenced_assets = HashSet::new();
    for asset in &manifest.assets {
        validate_archive_path(&asset.path)?;

        if !asset.path.starts_with("native/")
            || asset.binding_name.is_empty()
            || !binding_names.contains(asset.binding_name.as_str())
            || asset.target.is_empty()
            || !matches!(asset.kind.as_str(), "dynamic" | "static")
        {
            return Err(CalibreError::invalid_data(
                "native asset metadata is invalid",
            ));
        }

        if !referenced_assets.insert(asset.path.as_str()) {
            return Err(CalibreError::invalid_data(
                "duplicate native asset reference",
            ));
        }

        let mut entry = archive
            .by_name(&asset.path)
            .map_err(CalibreError::invalid_data)?;

        io::copy(&mut entry, &mut io::sink())?;
    }

    let archived_assets = entry_names
        .iter()
        .filter(|path| path.starts_with("native/"))
        .map(String::as_str)
        .collect::<HashSet<_>>();

    if archived_assets != referenced_assets {
        return Err(CalibreError::invalid_data(
            "archive native assets do not match the manifest",
        ));
    }

    Ok(manifest)
}

fn validate_archive_path(path: &str) -> Result<(), CalibreError> {
    if path.is_empty()
        || path.starts_with('/')
        || path.contains('\0')
        || path.contains('\\')
        || path.contains(':')
        || path
            .split('/')
            .any(|component| component.is_empty() || matches!(component, "." | ".."))
        || Path::new(path)
            .components()
            .any(|component| !matches!(component, Component::Normal(_)))
    {
        return Err(CalibreError::invalid_data(
            "archive entry path is not package-relative",
        ));
    }
    Ok(())
}
