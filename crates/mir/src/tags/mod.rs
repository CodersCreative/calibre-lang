use crate::{
    ast::{InlineMode, MiddleNode, MiddleNodeType, types::MirDataType},
    environment::MiddleEnvironment,
    errors::MiddleErr,
    scoping::ScopeId,
    symbols::{VariableKey, resolve::ResolutionOptions},
    translate::MirLowering,
};
use calibre_parser::ast::nodes::{
    AstNode, AstNodeType, VarType,
    functions::{AstCall, CallArg},
    types::Overload,
};
use std::{fmt::Debug, sync::Arc};
use ustr::{Ustr, UstrMap};
use wasm_sync::Mutex;

mod accessors;
mod builders;
pub mod context;
pub mod defaults;
mod embed;

pub type TagHandlerFn = Arc<
    Mutex<
        dyn Fn(
                &mut MiddleEnvironment,
                ScopeId,
                AstNode,
                Option<MirDataType>,
                Vec<AstNode>,
            ) -> Result<MiddleNode, MiddleErr>
            + Send
            + Sync,
    >,
>;

#[derive(Clone)]
pub struct TagHandler {
    pub handler: TagHandlerFn,
}

impl Debug for TagHandler {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "TagHandler")
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum TagInfo {
    Init(i32),
    Fin(i32),
    Default,
    Pure(MemoInfo),
    Builder,
    Panics,
    Bench,
    CallerContext,
    ReturnsGen,
    IgnoreInvalidReturn,
    IgnoreInvalidLet,
    IgnoreInvalidTypeCheck,
    IgnoreInvalidBinary,
    IgnoreInvalidComparison,
    IgnoreInvalidBoolean,
    Suite(Ustr),
    Todo(Option<Ustr>),
    Deprecated(Option<Ustr>),
    Skip(Option<Ustr>),
    Inline(InlineMode),
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct MemoInfo {
    pub memo: bool,
    pub params: Vec<Ustr>,
}

#[derive(Debug, Clone, Default)]
pub struct Tagging {
    pub tag_handlers: UstrMap<TagHandler>,
    pub init_functions: Vec<(i32, VariableKey)>,
    pub fin_functions: Vec<(i32, VariableKey)>,
    pub tag_info: Vec<TagInfo>,
    pub caller_context: UstrMap<Ustr>,
}

impl MiddleEnvironment {
    pub fn register_tag_handlers(&mut self) {
        let init_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             mut args: Vec<AstNode>| {
                let priority =
                    if let Some(val) = args.pop().and_then(|x| env.resolve_int(scope, &x, 0)) {
                        val as i32
                    } else {
                        100
                    };

                env.tagging.tag_info.push(TagInfo::Init(priority));
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("init"),
            TagHandler {
                handler: init_handler,
            },
        );

        let backend_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             args: Vec<AstNode>| {
                let mut build = false;

                for arg in args {
                    if let AstNodeType::StringLiteral(val) = arg.node_type
                        && env.backend.to_string() == val.value.text
                    {
                        build = true;
                        break;
                    }
                }

                if build {
                    let span = node.span;
                    node.lower(env, scope, span, data_type)
                } else {
                    Ok(MiddleNode::new(MiddleNodeType::EmptyLine, node.span))
                }
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("backend"),
            TagHandler {
                handler: backend_handler,
            },
        );

        // TODO Make sure it takes into account the actual triple we're building to like if we're using aot compilation
        let os_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             args: Vec<AstNode>| {
                let os = std::env::consts::OS;
                let family = std::env::consts::FAMILY;
                let mut targets = vec![os, family];

                if os == "macos" {
                    targets.push("darwin");
                }

                if family == "unix" {
                    targets.push("unix");
                }

                let mut build = false;

                for arg in args {
                    if let AstNodeType::StringLiteral(val) = arg.node_type
                        && targets.iter().any(|target| {
                            val.value.text == *target
                                || (val.value.text.contains('-')
                                    && val.value.text.contains(*target))
                        })
                    {
                        build = true;
                        break;
                    }
                }

                if build {
                    let span = node.span;
                    node.lower(env, scope, span, data_type)
                } else {
                    Ok(MiddleNode::new(MiddleNodeType::EmptyLine, node.span))
                }
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("os"),
            TagHandler {
                handler: os_handler,
            },
        );

        let fin_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             mut args: Vec<AstNode>| {
                let priority =
                    if let Some(val) = args.pop().and_then(|x| env.resolve_int(scope, &x, 0)) {
                        val as i32
                    } else {
                        100
                    };

                env.tagging.tag_info.push(TagInfo::Fin(priority));
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("fin"),
            TagHandler {
                handler: fin_handler,
            },
        );

        let default_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::Default);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("default"),
            TagHandler {
                handler: default_handler,
            },
        );

        let builder_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::Builder);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("builder"),
            TagHandler {
                handler: builder_handler,
            },
        );

        let builder_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::ReturnsGen);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("returns_gen"),
            TagHandler {
                handler: builder_handler,
            },
        );

        let panics_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::Panics);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("panics"),
            TagHandler {
                handler: panics_handler,
            },
        );

        let todo_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             mut args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::Todo(args.pop().and_then(
                    |x| match x.node_type {
                        AstNodeType::StringLiteral(x) => Some(Ustr::from(&x.value.text)),
                        _ => None,
                    },
                )));

                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("todo"),
            TagHandler {
                handler: todo_handler,
            },
        );

        let deprecated_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             mut args: Vec<AstNode>| {
                env.tagging
                    .tag_info
                    .push(TagInfo::Deprecated(args.pop().and_then(
                        |x| match &x.node_type {
                            AstNodeType::StringLiteral(x) => Some(Ustr::from(&x.value.text)),
                            _ => None,
                        },
                    )));

                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();
                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("deprecated"),
            TagHandler {
                handler: deprecated_handler,
            },
        );

        let skip_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             mut args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::Skip(args.pop().and_then(
                    |x| match &x.node_type {
                        AstNodeType::StringLiteral(x) => Some(Ustr::from(&x.value.text)),
                        _ => None,
                    },
                )));

                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();
                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("skip"),
            TagHandler {
                handler: skip_handler,
            },
        );

        let bench_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::Bench);

                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();
                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("bench"),
            TagHandler {
                handler: bench_handler,
            },
        );

        let suite_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             mut args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::Suite(
                    args.pop()
                        .map(|x| match &x.node_type {
                            AstNodeType::StringLiteral(x) => Ustr::from(&x.value.text),
                            _ => Ustr::default(),
                        })
                        .unwrap_or_default(),
                ));

                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();
                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("suite"),
            TagHandler {
                handler: suite_handler,
            },
        );

        let package_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                let middle = env.evaluate_with_package_injection(scope, node, data_type)?;
                Ok(middle)
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("package"),
            TagHandler {
                handler: package_handler,
            },
        );

        let caller_context_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::CallerContext);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("caller_context"),
            TagHandler {
                handler: caller_context_handler,
            },
        );

        let ignore_invalid_return_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::IgnoreInvalidReturn);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("ignore_invalid_return"),
            TagHandler {
                handler: ignore_invalid_return_handler,
            },
        );

        let ignore_invalid_let_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::IgnoreInvalidLet);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("ignore_invalid_let"),
            TagHandler {
                handler: ignore_invalid_let_handler,
            },
        );

        let ignore_invalid_type_check: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::IgnoreInvalidTypeCheck);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("ignore_invalid_type_check"),
            TagHandler {
                handler: ignore_invalid_type_check,
            },
        );

        let ignore_invalid_binary_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::IgnoreInvalidBinary);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("ignore_invalid_binary"),
            TagHandler {
                handler: ignore_invalid_binary_handler,
            },
        );

        let ignore_invalid_comparison_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::IgnoreInvalidComparison);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("ignore_invalid_comparison"),
            TagHandler {
                handler: ignore_invalid_comparison_handler,
            },
        );

        let ignore_invalid_boolean_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                env.tagging.tag_info.push(TagInfo::IgnoreInvalidBoolean);
                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("ignore_invalid_boolean"),
            TagHandler {
                handler: ignore_invalid_boolean_handler,
            },
        );

        let pure_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             args: Vec<AstNode>| {
                let mut memo = false;
                let mut params = Vec::new();

                for arg in args {
                    match env.resolve_macro_constant_or_node(scope, arg).node_type {
                        AstNodeType::Identifier(x) =>
                        {
                            #[allow(clippy::single_match)]
                            match x.value.get_ident().text().trim() {
                                "memo" => memo = true,
                                _ => {}
                            }
                        }
                        AstNodeType::IntLiteral(x) => {
                            if memo {
                                params.push(Ustr::from(&x.value.to_string()));
                            }
                        }
                        AstNodeType::CallExpression(AstCall {
                            string_fn: None,
                            caller,
                            args,
                            ..
                        }) => {
                            let AstNodeType::Identifier(x) = caller.node_type else {
                                continue;
                            };

                            #[allow(clippy::single_match)]
                            match x.value.get_ident().text().trim() {
                                "memo" => memo = true,
                                _ => {}
                            }

                            if memo {
                                for arg in args {
                                    let CallArg::Value(x) = arg else {
                                        continue;
                                    };
                                    match env.resolve_macro_constant_or_node(scope, x).node_type {
                                        AstNodeType::Identifier(x) => {
                                            params.push(Ustr::from(
                                                x.value.get_ident().text().trim(),
                                            ));
                                        }
                                        AstNodeType::IntLiteral(x) => {
                                            params.push(Ustr::from(&x.value.to_string()));
                                        }
                                        _ => {}
                                    }
                                }
                            }
                        }
                        _ => {}
                    }
                }

                env.tagging
                    .tag_info
                    .push(TagInfo::Pure(MemoInfo { memo, params }));

                let span = node.span;
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("pure"),
            TagHandler {
                handler: pure_handler,
            },
        );

        let current_context_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             _args: Vec<AstNode>| {
                let middle = env.evaluate_with_current_context_injection(scope, node, data_type)?;
                Ok(middle)
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("current_context"),
            TagHandler {
                handler: current_context_handler,
            },
        );

        let task_local_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             mut node: AstNode,
             data_type: Option<MirDataType>,
             args: Vec<AstNode>| {
                let node_span = node.span;

                if !args.is_empty() {
                    return Err(env
                        .context
                        .err_at_span(node_span, MiddleErr::InvalidTaskLocal));
                }

                if let AstNodeType::VariableDeclaration(decl) = &mut node.node_type {
                    let function_like = matches!(
                        &decl.value.node_type,
                        AstNodeType::FunctionDeclaration(_) | AstNodeType::FnMatchDeclaration(_)
                    );

                    if decl.var_type == VarType::Constant && !function_like {
                        decl.var_type = VarType::Immutable;
                    }
                } else {
                    return Err(env
                        .context
                        .err_at_span(node_span, MiddleErr::InvalidTaskLocal));
                }

                let middle = node.lower(env, scope, node_span, data_type)?;

                if let MiddleNodeType::VariableDeclaration(decl) = &middle.node_type
                    && let Some(variable) = env.symbols.variables.get_mut(&decl.identifier)
                {
                    variable.task_local = true;
                }

                Ok(middle)
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("task_local"),
            TagHandler {
                handler: task_local_handler,
            },
        );

        let overload_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             mut args: Vec<AstNode>| {
                let span = node.span;

                let operator = match args.pop().map(|x| x.node_type) {
                    Some(AstNodeType::StringLiteral(x)) => x.value,
                    _ => {
                        return Err(env.context.err_at_span(
                            span,
                            MiddleErr::Overload(String::from(
                                "@overload tag expects the operators to be within a string",
                            )),
                        ));
                    }
                };

                let node_type = match node.node_type {
                    AstNodeType::FnMatchDeclaration(function) => {
                        AstNodeType::FunctionDeclaration(function.to_function(span))
                    }
                    x => x,
                };

                match node_type {
                    AstNodeType::FunctionDeclaration(x) => {
                        let generics = x
                            .header
                            .generics
                            .0
                            .iter()
                            .map(|x| {
                                env.resolve(scope, x, ResolutionOptions::default().with_dollar())
                                    .map(|x| x.unwrap_dollar())
                            })
                            .collect::<Result<Vec<_>, _>>()?;

                        let overload = Overload {
                            operator,
                            body: x.body,
                            header: x.header,
                        };

                        if let Some(processed) = env.process_overload(scope, overload, generics)? {
                            env.symbols.overloads.push(processed);
                        }
                    }
                    AstNodeType::VariableDeclaration(x) => {
                        let value = match x.value.node_type.clone() {
                            AstNodeType::FnMatchDeclaration(function) => {
                                AstNodeType::FunctionDeclaration(function.to_function(span))
                            }
                            x => x,
                        };

                        match value {
                            AstNodeType::FunctionDeclaration(x) => {
                                let generics = x
                                    .header
                                    .generics
                                    .0
                                    .iter()
                                    .map(|x| {
                                        env.resolve(
                                            scope,
                                            x,
                                            ResolutionOptions::default().with_dollar(),
                                        )
                                        .map(|x| x.unwrap_dollar())
                                    })
                                    .collect::<Result<Vec<_>, _>>()?;

                                let overload = Overload {
                                    operator,
                                    body: x.body,
                                    header: x.header,
                                };

                                if let Some(processed) =
                                    env.process_overload(scope, overload, generics)?
                                {
                                    env.symbols.overloads.push(processed);
                                }
                            }
                            x => {
                                return Err(env.context.err_at_span(
                                    span,
                                    MiddleErr::Overload(format!(
                                        "@overload tag cannot handle this node : {x}"
                                    )),
                                ));
                            }
                        }

                        return x.lower(env, scope, span, data_type);
                    }
                    x => {
                        return Err(env.context.err_at_span(
                            span,
                            MiddleErr::Overload(format!(
                                "@overload tag cannot handle this node : {x}"
                            )),
                        ));
                    }
                }

                Ok(MiddleNode::new(MiddleNodeType::EmptyLine, span))
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("overload"),
            TagHandler {
                handler: overload_handler,
            },
        );

        let inline_handler: TagHandlerFn = Arc::new(Mutex::new(
            |env: &mut MiddleEnvironment,
             scope: ScopeId,
             node: AstNode,
             data_type: Option<MirDataType>,
             mut args: Vec<AstNode>| {
                let span = node.span;

                let mode = match args.pop() {
                    Some(arg) => match &arg.node_type {
                        AstNodeType::Identifier(x) if x.value.get_ident().text() == "never" => {
                            InlineMode::Never
                        }
                        AstNodeType::Identifier(x) if x.value.get_ident().text() == "always" => {
                            InlineMode::Always
                        }
                        _ => {
                            return Err(env
                                .context
                                .err_at_span(span, MiddleErr::InvalidTag("inline".to_string())));
                        }
                    },
                    None => InlineMode::Always,
                };

                if matches!(node.node_type, AstNodeType::CallExpression(_)) {
                    let mut middle = node.lower(env, scope, span, data_type)?;

                    if let MiddleNodeType::CallExpression(call) = &mut middle.node_type {
                        call.inline = mode;
                    }

                    return Ok(middle);
                }

                env.tagging.tag_info.push(TagInfo::Inline(mode));
                let middle = node.lower(env, scope, span, data_type);
                let _ = env.tagging.tag_info.pop();

                middle
            },
        ));

        self.tagging.tag_handlers.insert(
            Ustr::from("inline"),
            TagHandler {
                handler: inline_handler,
            },
        );

        self.register_embed_handler();
    }
}
