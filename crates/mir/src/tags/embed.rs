use super::TagHandler;
use crate::{
    ast::types::MirDataType, environment::MiddleEnvironment, errors::MiddleErr, scoping::ScopeId,
    tags::TagHandlerFn, translate::MirLowering,
};
use calibre_parser::{
    Span,
    ast::{
        nodes::{AstNode, AstNodeType, functions::CallArg, lists::AstList},
        types::ParserDataType,
    },
};
use std::{
    path::{Path, PathBuf},
    sync::Arc,
};
use ustr::Ustr;
use wasm_sync::Mutex;

enum EmbedNode {
    File {
        name: String,
        path: String,
        data: Vec<u8>,
    },
    Dir {
        name: String,
        path: String,
        entries: Vec<EmbedNode>,
        len: u64,
    },
}

fn embed_err(span: Span, msg: impl ToString) -> MiddleErr {
    MiddleErr::At(span, Box::new(MiddleErr::InvalidEmbed(msg.to_string())))
}

impl EmbedNode {
    pub fn node(&self, span: Span) -> AstNode {
        self.dir_node(span)
            .or_else(|| self.file_node(span))
            .expect("Impossible for node to be neither a dir nor file")
    }

    fn file_node(&self, span: Span) -> Option<AstNode> {
        let EmbedNode::File { name, path, data } = self else {
            return None;
        };

        Some(AstNode::struct_map(
            span,
            "EmbeddedFile",
            vec![
                (Ustr::from("name"), AstNode::string(span, name)),
                (Ustr::from("path"), AstNode::string(span, path)),
                (
                    Ustr::from("len"),
                    AstNode::int(span, format!("{}u", data.len())),
                ),
                (Ustr::from("data"), AstNode::bytes(span, data)),
            ],
        ))
    }

    fn dir_node(&self, span: Span) -> Option<AstNode> {
        let EmbedNode::Dir {
            name,
            path,
            entries,
            len,
        } = self
        else {
            return None;
        };

        let files: Vec<AstNode> = entries.iter().filter_map(|e| e.file_node(span)).collect();

        let dirs: Vec<AstNode> = entries.iter().filter_map(|e| e.dir_node(span)).collect();

        Some(AstNode::struct_map(
            span,
            "EmbeddedDir",
            vec![
                (Ustr::from("name"), AstNode::string(span, name)),
                (Ustr::from("path"), AstNode::string(span, path)),
                (Ustr::from("len"), AstNode::int(span, format!("{len}u"))),
                (
                    Ustr::from("files"),
                    AstNode::new(
                        span,
                        AstNodeType::ListLiteral(AstList {
                            data_type: ParserDataType::object(span, "EmbeddedFile"),
                            values: files,
                        }),
                    ),
                ),
                (
                    Ustr::from("dirs"),
                    AstNode::new(
                        span,
                        AstNodeType::ListLiteral(AstList {
                            data_type: ParserDataType::object(span, "EmbeddedDir"),
                            values: dirs,
                        }),
                    ),
                ),
            ],
        ))
    }

    pub fn load(span: Span, path: &Path, relative: String) -> Result<EmbedNode, MiddleErr> {
        let name = path
            .file_name()
            .map(|x| x.to_string_lossy().into_owned())
            .unwrap_or_else(|| relative.clone());

        if path.exists() {
            Self::load_disk(path, name, relative.clone())
        } else {
            Self::load_bundled(&path.to_string_lossy(), name, relative.clone()).ok_or_else(|| {
                embed_err(
                    span,
                    format!("unable to embed `{relative}`: path not found"),
                )
            })
        }
    }

    fn load_disk(path: &Path, name: String, relative: String) -> Result<EmbedNode, MiddleErr> {
        let meta = std::fs::metadata(path).map_err(|e| MiddleErr::FileReadFailed {
            path: path.to_path_buf(),
            error: e.to_string(),
        })?;

        if meta.is_dir() {
            let mut children: Vec<_> = std::fs::read_dir(path)
                .map_err(|e| MiddleErr::FileReadFailed {
                    path: path.to_path_buf(),
                    error: e.to_string(),
                })?
                .filter_map(|e| e.ok())
                .collect();

            children.sort_by_key(|e| e.file_name());

            let mut entries = Vec::new();
            let mut len = 0;

            for child in children {
                let child_name = child.file_name().to_string_lossy().into_owned();
                let child_relative = format!("{relative}/{child_name}");
                let node = Self::load_disk(&child.path(), child_name, child_relative)?;

                match &node {
                    EmbedNode::File { data, .. } => len += data.len() as u64,
                    EmbedNode::Dir { len: l, .. } => len += l,
                }

                entries.push(node);
            }

            Ok(EmbedNode::Dir {
                name,
                path: relative,
                entries,
                len,
            })
        } else {
            let data = std::fs::read(path).map_err(|e| MiddleErr::FileReadFailed {
                path: path.to_path_buf(),
                error: e.to_string(),
            })?;

            Ok(EmbedNode::File {
                name,
                path: relative,
                data,
            })
        }
    }

    fn load_bundled(path: &str, name: String, relative: String) -> Option<EmbedNode> {
        use calibre_std::STD_DIR;

        if let Some(file) = STD_DIR.get_file(path) {
            return Some(EmbedNode::File {
                name,
                path: relative,
                data: file.contents().to_vec(),
            });
        }

        let dir = STD_DIR.get_dir(path)?;
        Self::load_bundled_dir(dir, name, relative)
    }

    fn load_bundled_dir(
        dir: &calibre_std::include_dir::Dir<'static>,
        name: String,
        relative: String,
    ) -> Option<EmbedNode> {
        use calibre_std::include_dir::DirEntry;

        let mut entries: Vec<_> = dir.entries().iter().collect();
        entries.sort_by_key(|e| e.path().file_name().map(|x| x.to_os_string()));

        let mut nodes = Vec::new();
        let mut len = 0u64;

        for entry in entries {
            let child_name = entry.path().file_name()?.to_string_lossy().into_owned();
            let child_rel = format!("{relative}/{child_name}");

            let node = match entry {
                DirEntry::File(file) => EmbedNode::File {
                    name: child_name,
                    path: child_rel,
                    data: file.contents().to_vec(),
                },
                DirEntry::Dir(d) => Self::load_bundled_dir(d, child_name, child_rel)?,
            };

            match &node {
                EmbedNode::File { data, .. } => len += data.len() as u64,
                EmbedNode::Dir { len: l, .. } => len += l,
            }

            nodes.push(node);
        }

        Some(EmbedNode::Dir {
            name,
            path: relative,
            entries: nodes,
            len,
        })
    }
}

fn parse_embed_call(span: Span, node: &AstNode) -> Result<(bool, String), MiddleErr> {
    let AstNodeType::CallExpression(call) = &node.node_type else {
        return Err(embed_err(
            span,
            "@embed must be followed by a call to `file(\"path\")` or `dir(\"path\")`",
        ));
    };

    let AstNodeType::Identifier(identifier) = &call.caller.node_type else {
        return Err(embed_err(
            span,
            "@embed must be followed by a call to `file(\"path\")` or `dir(\"path\")`",
        ));
    };

    let is_dir = match identifier.value.get_ident().text().as_str() {
        "file" => false,
        "dir" => true,
        _ => {
            return Err(embed_err(
                span,
                "@embed only accepts `file(\"path\")` or `dir(\"path\")`",
            ));
        }
    };

    if call.args.len() != 1 {
        return Err(embed_err(span, "@embed expects exactly one path argument"));
    }

    let CallArg::Value(arg) = &call.args[0] else {
        return Err(embed_err(span, "@embed path must be a string literal"));
    };

    let AstNodeType::StringLiteral(lit) = &arg.node_type else {
        return Err(embed_err(span, "@embed path must be a string literal"));
    };

    Ok((is_dir, lit.value.text.to_string()))
}

impl MiddleEnvironment {
    pub fn register_embed_handler(&mut self) {
        let handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             args: Vec<AstNode>| {
                let span = node.span;

                if !args.is_empty() {
                    return Err(embed_err(span, "@embed does not take tag arguments"));
                }

                let (is_dir, embed_path) = parse_embed_call(span, &node)?;

                let fs_path: PathBuf = if Path::new(&embed_path).is_absolute() {
                    PathBuf::from(&embed_path)
                } else {
                    env.scoping
                        .scope_or_err(scope)?
                        .path
                        .parent()
                        .map(|p| p.join(&embed_path))
                        .unwrap_or_else(|| PathBuf::from(&embed_path))
                };

                let node_tree = EmbedNode::load(span, &fs_path, embed_path.clone())?;

                if is_dir && !matches!(node_tree, EmbedNode::Dir { .. }) {
                    return Err(embed_err(
                        span,
                        format!("@embed dir(\"{embed_path}\") did not resolve to a directory"),
                    ));
                }

                if !is_dir && !matches!(node_tree, EmbedNode::File { .. }) {
                    return Err(embed_err(
                        span,
                        format!("@embed file(\"{embed_path}\") did not resolve to a file"),
                    ));
                }

                let ast = node_tree.node(span);
                ast.lower(env, scope, span, data_type)
            },
        ));

        self.tagging
            .tag_handlers
            .insert(Ustr::from("embed"), TagHandler { handler });
    }
}
