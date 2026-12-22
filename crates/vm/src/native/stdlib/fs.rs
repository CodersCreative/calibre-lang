use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_host, resolve_str},
    },
    value::{GcMap, GcVec, RuntimeValue, StringReader, ValueSlot, host_wrap},
};
use calibre_parser::ast::{ObjectMap, types::ParserInnerType};
use dumpster::sync::Gc;
use std::sync::Arc;
use std::{
    fs::{DirEntry, File, Metadata, OpenOptions},
    time::Duration,
};
use std::{
    hash::{Hash, Hasher},
    io::{Read, Write},
};
use std::{io::BufReader, path::PathBuf};
use ustr::Ustr;
use wasm_sync::Mutex;

// Path

pub struct FsPathNew;

impl NativeFunction for FsPathNew {
    fn name(&self) -> String {
        String::from("fs.path_new")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_str(env, pop_or_null(&mut args))?;

        let path_buf = PathBuf::from(path.as_str());
        Ok(RuntimeValue::Host(host_wrap(Mutex::new(path_buf))))
    }
}

pub struct FsPathAsStr;

impl NativeFunction for FsPathAsStr {
    fn name(&self) -> String {
        String::from("fs.path_as_str")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Str(Ustr::from(
            &path
                .lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<PathBuf>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?
                .to_string_lossy(),
        )))
    }
}

pub struct FsPathExists;

impl NativeFunction for FsPathExists {
    fn name(&self) -> String {
        String::from("fs.path_exists")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(
            path.lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<PathBuf>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?
                .exists(),
        ))
    }
}

pub struct FsPathFileType;

impl NativeFunction for FsPathFileType {
    fn name(&self) -> String {
        String::from("fs.path_file_type")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;
        let path_lock = path.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

        let path_buf = path_lock
            .as_any()
            .downcast_ref::<PathBuf>()
            .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(RuntimeValue::Null),
                target_type: ParserInnerType::Host,
            })?;

        Ok(RuntimeValue::Aggregate(
            None,
            Gc::new(GcMap::new(ObjectMap(vec![
                (
                    Ustr::from("is_file"),
                    RuntimeValue::Bool(path_buf.is_file()),
                ),
                (Ustr::from("is_dir"), RuntimeValue::Bool(path_buf.is_dir())),
                (
                    Ustr::from("is_symlink"),
                    RuntimeValue::Bool(path_buf.is_symlink()),
                ),
            ]))),
        ))
    }
}

pub struct FsPathCanonicalize;

impl NativeFunction for FsPathCanonicalize {
    fn name(&self) -> String {
        String::from("fs.path_canonicalize")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;

        match path
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<PathBuf>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .canonicalize()
        {
            Ok(canonical) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                RuntimeValue::Host(host_wrap(Mutex::new(canonical))),
            )))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsPathParent;

impl NativeFunction for FsPathParent {
    fn name(&self) -> String {
        String::from("fs.path_parent")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;

        match path
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<PathBuf>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .parent()
        {
            Some(parent) => Ok(RuntimeValue::Option(Some(ValueSlot::new(
                RuntimeValue::Host(host_wrap(Mutex::new(parent.to_path_buf()))),
            )))),
            None => Ok(RuntimeValue::Option(None)),
        }
    }
}

pub struct FsPathFileName;

impl NativeFunction for FsPathFileName {
    fn name(&self) -> String {
        String::from("fs.path_file_name")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;

        match path
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<PathBuf>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .file_name()
        {
            Some(name) => Ok(RuntimeValue::Option(Some(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&name.to_string_lossy())),
            )))),
            None => Ok(RuntimeValue::Option(None)),
        }
    }
}

pub struct FsPathExtension;

impl NativeFunction for FsPathExtension {
    fn name(&self) -> String {
        String::from("fs.path_extension")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;

        match path
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<PathBuf>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .extension()
        {
            Some(ext) => Ok(RuntimeValue::Option(Some(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&ext.to_string_lossy())),
            )))),
            None => Ok(RuntimeValue::Option(None)),
        }
    }
}

pub struct FsPathStem;

impl NativeFunction for FsPathStem {
    fn name(&self) -> String {
        String::from("fs.path_stem")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;

        match path
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<PathBuf>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .file_stem()
        {
            Some(stem) => Ok(RuntimeValue::Option(Some(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&stem.to_string_lossy())),
            )))),
            None => Ok(RuntimeValue::Option(None)),
        }
    }
}

pub struct FsPathJoin;

impl NativeFunction for FsPathJoin {
    fn name(&self) -> String {
        String::from("fs.path_join")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let other = resolve_str(env, pop_or_null(&mut args))?;
        let path = resolve_host(env, pop_or_null(&mut args))?;

        path.lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any_mut()
            .downcast_mut::<PathBuf>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .push(other.as_str());
        Ok(RuntimeValue::Null)
    }
}

pub struct FsPathWithExtension;

impl NativeFunction for FsPathWithExtension {
    fn name(&self) -> String {
        String::from("fs.path_with_extension")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let other = resolve_str(env, pop_or_null(&mut args))?;
        let path = resolve_host(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Host(host_wrap(Mutex::new(
            path.lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<PathBuf>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?
                .with_extension(other.as_str()),
        ))))
    }
}

pub struct FsPathWithFileName;

impl NativeFunction for FsPathWithFileName {
    fn name(&self) -> String {
        String::from("fs.path_with_file_name")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let other = resolve_str(env, pop_or_null(&mut args))?;
        let path = resolve_host(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Host(host_wrap(Mutex::new(
            path.lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<PathBuf>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?
                .with_file_name(other.as_str()),
        ))))
    }
}

pub struct FsPathReadDir;

impl NativeFunction for FsPathReadDir {
    fn name(&self) -> String {
        String::from("fs.path_read_dir")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;

        match std::fs::read_dir(
            path.lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<PathBuf>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?,
        ) {
            Ok(entries) => {
                let mut out = Vec::new();
                for entry in entries {
                    match entry {
                        Ok(entry) => {
                            out.push(RuntimeValue::Host(host_wrap(Mutex::new(
                                HostDirEntry::from(entry),
                            ))));
                        }
                        Err(err) => {
                            return Ok(RuntimeValue::Result(Err(ValueSlot::new(
                                RuntimeValue::Str(Ustr::from(&err.to_string())),
                            ))));
                        }
                    }
                }
                Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                    RuntimeValue::List(GcVec::new(out)),
                ))))
            }
            Err(err) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&err.to_string())),
            )))),
        }
    }
}

// DirEntry

#[derive(Debug)]
pub struct HostDirEntry(pub DirEntry);

impl Hash for HostDirEntry {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.path().hash(state);
    }
}

impl From<DirEntry> for HostDirEntry {
    fn from(value: DirEntry) -> Self {
        Self(value)
    }
}

#[derive(Debug)]
pub struct HostMetadata(pub Metadata);

impl Hash for HostMetadata {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.len().hash(state);
    }
}

impl From<Metadata> for HostMetadata {
    fn from(value: Metadata) -> Self {
        Self(value)
    }
}

pub struct FsDirEntryPath;

impl NativeFunction for FsDirEntryPath {
    fn name(&self) -> String {
        String::from("fs.direntry_path")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let entry = resolve_host(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Host(host_wrap(Mutex::new(
            entry
                .lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<HostDirEntry>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?
                .0
                .path(),
        ))))
    }
}

pub struct FsDirEntryFileName;

impl NativeFunction for FsDirEntryFileName {
    fn name(&self) -> String {
        String::from("fs.direntry_file_name")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let entry = resolve_host(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Str(Ustr::from(
            &entry
                .lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<HostDirEntry>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?
                .0
                .file_name()
                .to_string_lossy(),
        )))
    }
}

pub struct FsDirEntryFileType;

impl NativeFunction for FsDirEntryFileType {
    fn name(&self) -> String {
        String::from("fs.direntry_file_type")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let entry = resolve_host(env, pop_or_null(&mut args))?;

        match entry
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<HostDirEntry>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .file_type()
        {
            Ok(ft) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                RuntimeValue::Aggregate(
                    None,
                    Gc::new(GcMap::new(ObjectMap(vec![
                        (Ustr::from("is_dir"), RuntimeValue::Bool(ft.is_dir())),
                        (Ustr::from("is_file"), RuntimeValue::Bool(ft.is_file())),
                        (
                            Ustr::from("is_symlink"),
                            RuntimeValue::Bool(ft.is_symlink()),
                        ),
                    ]))),
                ),
            )))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsPathMetadata;

impl NativeFunction for FsPathMetadata {
    fn name(&self) -> String {
        String::from("fs.path_metadata")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;

        let path = path
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<PathBuf>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .clone();

        match std::fs::metadata(path) {
            Ok(meta) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                RuntimeValue::Host(host_wrap(Mutex::new(HostMetadata::from(meta)))),
            )))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsDirEntryMetadata;

impl NativeFunction for FsDirEntryMetadata {
    fn name(&self) -> String {
        String::from("fs.direntry_metadata")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let entry = resolve_host(env, pop_or_null(&mut args))?;

        match entry
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<HostDirEntry>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .metadata()
        {
            Ok(meta) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                RuntimeValue::Host(host_wrap(Mutex::new(HostMetadata::from(meta)))),
            )))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

// Metadata

pub struct FsMetadataFileType;

impl NativeFunction for FsMetadataFileType {
    fn name(&self) -> String {
        String::from("fs.metadata_file_type")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let meta = resolve_host(env, pop_or_null(&mut args))?;
        let meta_lock = meta.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

        let meta_data = &meta_lock
            .as_any()
            .downcast_ref::<HostMetadata>()
            .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(RuntimeValue::Null),
                target_type: ParserInnerType::Host,
            })?
            .0;

        Ok(RuntimeValue::Aggregate(
            None,
            Gc::new(GcMap::new(ObjectMap(vec![
                (
                    Ustr::from("is_file"),
                    RuntimeValue::Bool(meta_data.is_file()),
                ),
                (Ustr::from("is_dir"), RuntimeValue::Bool(meta_data.is_dir())),
                (
                    Ustr::from("is_symlink"),
                    RuntimeValue::Bool(meta_data.is_symlink()),
                ),
            ]))),
        ))
    }
}

pub struct FsMetadataLen;

impl NativeFunction for FsMetadataLen {
    fn name(&self) -> String {
        String::from("fs.metadata_len")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let meta = resolve_host(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::UInt(
            meta.lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<HostMetadata>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?
                .0
                .len() as usize,
        ))
    }
}

pub struct FsMetadataModified;

impl NativeFunction for FsMetadataModified {
    fn name(&self) -> String {
        String::from("fs.metadata_modified")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let meta = resolve_host(env, pop_or_null(&mut args))?;

        match meta
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<HostMetadata>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .modified()
        {
            Ok(time) => {
                let duration: Duration = time
                    .duration_since(std::time::SystemTime::UNIX_EPOCH)
                    .unwrap_or_default();

                Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                    RuntimeValue::UInt(duration.as_millis() as usize),
                ))))
            }
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsMetadataCreated;

impl NativeFunction for FsMetadataCreated {
    fn name(&self) -> String {
        String::from("fs.metadata_created")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let meta = resolve_host(env, pop_or_null(&mut args))?;

        match meta
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<HostMetadata>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .created()
        {
            Ok(time) => {
                let duration: Duration = time
                    .duration_since(std::time::SystemTime::UNIX_EPOCH)
                    .unwrap_or_default();

                Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                    RuntimeValue::UInt(duration.as_millis() as usize),
                ))))
            }
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsMetadataAccessed;

impl NativeFunction for FsMetadataAccessed {
    fn name(&self) -> String {
        String::from("fs.metadata_accessed")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let meta = resolve_host(env, pop_or_null(&mut args))?;

        match meta
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<HostMetadata>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .accessed()
        {
            Ok(time) => {
                let duration: Duration = time
                    .duration_since(std::time::SystemTime::UNIX_EPOCH)
                    .unwrap_or_default();

                Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                    RuntimeValue::UInt(duration.as_millis() as usize),
                ))))
            }
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsMetadataIsReadOnly;

impl NativeFunction for FsMetadataIsReadOnly {
    fn name(&self) -> String {
        String::from("fs.metadata_is_readonly")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let meta = resolve_host(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(
            meta.lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<HostMetadata>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?
                .0
                .permissions()
                .readonly(),
        ))
    }
}

// File

#[derive(Debug)]
pub struct HostFile(pub File);

impl Hash for HostFile {
    fn hash<H: Hasher>(&self, state: &mut H) {
        if let Ok(x) = self.0.metadata() {
            x.len().hash(state)
        }
    }
}

impl From<File> for HostFile {
    fn from(value: File) -> Self {
        Self(value)
    }
}

pub struct FsFileOpen;

impl NativeFunction for FsFileOpen {
    fn name(&self) -> String {
        String::from("fs.file_open")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let mode = resolve_str(env, pop_or_null(&mut args))?;
        let path = resolve_host(env, pop_or_null(&mut args))?;

        let mut options = OpenOptions::new();
        match mode.as_str() {
            "r" => options.read(true),
            "w" => options.write(true).create(true).truncate(true),
            "a" => options.write(true).create(true).append(true),
            "r+" | "rw" | "wr" => options.read(true).write(true),
            "w+" => options.read(true).write(true).create(true).truncate(true),
            "a+" => options.read(true).write(true).create(true).append(true),
            _ => {
                return Ok(RuntimeValue::Result(Err(ValueSlot::new(
                    RuntimeValue::Str(Ustr::from("invalid mode")),
                ))));
            }
        };

        match options.open(
            path.lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any()
                .downcast_ref::<PathBuf>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host,
                })?,
        ) {
            Ok(file) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                RuntimeValue::Host(host_wrap(Mutex::new(HostFile::from(file)))),
            )))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsFileClose;

impl NativeFunction for FsFileClose {
    fn name(&self) -> String {
        String::from("fs.file_close")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let file = resolve_host(env, pop_or_null(&mut args))?;

        match file
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any_mut()
            .downcast_mut::<HostFile>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .flush()
        {
            Ok(_) => (),
            Err(e) => {
                return Ok(RuntimeValue::Result(Err(ValueSlot::new(
                    RuntimeValue::Str(Ustr::from(&e.to_string())),
                ))));
            }
        }
        Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null))))
    }
}

pub struct FsFileWrite;

impl NativeFunction for FsFileWrite {
    fn name(&self) -> String {
        String::from("fs.file_write")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let content = resolve_str(env, pop_or_null(&mut args))?;
        let file = resolve_host(env, pop_or_null(&mut args))?;

        match file
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any_mut()
            .downcast_mut::<HostFile>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .write_all(content.as_bytes())
        {
            Ok(_) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null)))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsFileWriteLine;

impl NativeFunction for FsFileWriteLine {
    fn name(&self) -> String {
        String::from("fs.file_write_line")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let content = resolve_str(env, pop_or_null(&mut args))?;
        let file = resolve_host(env, pop_or_null(&mut args))?;

        match writeln!(
            file.lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?
                .as_any_mut()
                .downcast_mut::<HostFile>()
                .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(RuntimeValue::Null),
                    target_type: ParserInnerType::Host
                })?
                .0,
            "{}",
            content
        ) {
            Ok(_) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null)))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsFileReadAll;

impl NativeFunction for FsFileReadAll {
    fn name(&self) -> String {
        String::from("fs.file_read_all")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let file = resolve_host(env, pop_or_null(&mut args))?;

        let mut content = String::new();

        match file
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any_mut()
            .downcast_mut::<HostFile>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .read_to_string(&mut content)
        {
            Ok(_) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Str(
                Ustr::from(&content),
            ))))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsFileReadBytes;

impl NativeFunction for FsFileReadBytes {
    fn name(&self) -> String {
        String::from("fs.file_read_bytes")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let file = resolve_host(env, pop_or_null(&mut args))?;
        let mut buf = Vec::new();

        match file
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any_mut()
            .downcast_mut::<HostFile>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .read_to_end(&mut buf)
        {
            Ok(_) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                RuntimeValue::List(GcVec::new(
                    buf.iter().map(|b| RuntimeValue::Byte(*b)).collect(),
                )),
            )))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsFileStreamLines;

impl NativeFunction for FsFileStreamLines {
    fn name(&self) -> String {
        String::from("fs.file_stream_lines")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let file = resolve_host(env, pop_or_null(&mut args))?;

        let host_file = file
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any_mut()
            .downcast_mut::<HostFile>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .try_clone()
            .map_err(|e| RuntimeError::Io(e.to_string()))?;

        let reader = BufReader::new(host_file);

        Ok(RuntimeValue::Reader(StringReader(Arc::new(Mutex::new(
            reader,
        )))))
    }
}

pub struct FsFileFlush;

impl NativeFunction for FsFileFlush {
    fn name(&self) -> String {
        String::from("fs.file_flush")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let file = resolve_host(env, pop_or_null(&mut args))?;

        match file
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any_mut()
            .downcast_mut::<HostFile>()
            .ok_or_else(|| RuntimeError::UnexpectedType(Box::new(RuntimeValue::Null)))?
            .0
            .flush()
        {
            Ok(_) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null)))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

// Dir

pub struct FsDirCreate;

impl NativeFunction for FsDirCreate {
    fn name(&self) -> String {
        String::from("fs.dir_create")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_str(env, pop_or_null(&mut args))?;

        match std::fs::create_dir(path.as_str()) {
            Ok(_) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null)))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsDirCreateAll;

impl NativeFunction for FsDirCreateAll {
    fn name(&self) -> String {
        String::from("fs.dir_create_all")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_str(env, pop_or_null(&mut args))?;

        match std::fs::create_dir_all(path.as_str()) {
            Ok(_) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null)))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsDirRemove;

impl NativeFunction for FsDirRemove {
    fn name(&self) -> String {
        String::from("fs.dir_remove")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_str(env, pop_or_null(&mut args))?;

        match std::fs::remove_dir(path.as_str()) {
            Ok(_) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null)))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct FsDirRemoveAll;

impl NativeFunction for FsDirRemoveAll {
    fn name(&self) -> String {
        String::from("fs.dir_remove_all")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_str(env, pop_or_null(&mut args))?;

        match std::fs::remove_dir_all(path.as_str()) {
            Ok(_) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Null)))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}
