// TODO Create a shared crate with the cranelift runtime and the VM and move this there

#[derive(Debug, Clone, PartialEq)]
pub struct TypeExpr {
    pub text: String,
    pub kind: TypeExprKind,
}

#[derive(Debug, Clone, PartialEq)]
pub enum TypeExprKind {
    Name,
    Applied {
        name: String,
        args: Vec<TypeExpr>,
    },
    Optional(Box<TypeExpr>),
    Result {
        left: Box<TypeExpr>,
        right: Box<TypeExpr>,
    },
}

impl TypeExpr {
    pub fn parse(input: impl AsRef<str>) -> Option<TypeExpr> {
        let input = input.as_ref().trim();
        if input.is_empty() {
            return None;
        }

        if input.starts_with('<') {
            if !input.ends_with('>') {
                return None;
            }

            let args = split_args(&input[1..input.len() - 1])
                .into_iter()
                .map(TypeExpr::parse)
                .collect::<Option<Vec<_>>>()?;

            return Some(TypeExpr {
                text: input.to_string(),
                kind: TypeExprKind::Applied {
                    name: "tuple".to_string(),
                    args,
                },
            });
        }

        if let Some((left, right)) = split_top_level(input, '!') {
            return Some(TypeExpr {
                text: input.to_string(),
                kind: TypeExprKind::Result {
                    left: Box::new(TypeExpr::parse(left)?),
                    right: Box::new(TypeExpr::parse(right)?),
                },
            });
        }

        if let Some(inner) = input.strip_suffix('?') {
            let inner = TypeExpr::parse(inner)?;
            return Some(TypeExpr {
                text: input.to_string(),
                kind: TypeExprKind::Optional(Box::new(inner)),
            });
        }

        if let Some((base, args)) = strip_generic(input) {
            let args = split_args(args)
                .into_iter()
                .map(TypeExpr::parse)
                .collect::<Option<Vec<_>>>()?;

            return Some(TypeExpr {
                text: input.to_string(),
                kind: TypeExprKind::Applied {
                    name: base.to_string(),
                    args,
                },
            });
        }

        Some(TypeExpr {
            text: input.to_string(),
            kind: TypeExprKind::Name,
        })
    }
}

pub fn split_top_level(input: &str, needle: char) -> Option<(&str, &str)> {
    let mut angle = 0i32;
    let mut paren = 0i32;

    for (index, ch) in input.char_indices() {
        match ch {
            '<' => angle += 1,
            '>' => angle -= 1,
            '(' => paren += 1,
            ')' => paren -= 1,
            _ if ch == needle && angle == 0 && paren == 0 => {
                return Some((&input[..index], &input[index + ch.len_utf8()..]));
            }
            _ => {}
        }
    }

    None
}

pub fn split_args(input: &str) -> Vec<&str> {
    let mut args = Vec::new();
    let mut angle = 0i32;
    let mut paren = 0i32;
    let mut start = 0usize;

    for (index, ch) in input.char_indices() {
        match ch {
            '<' => angle += 1,
            '>' => angle -= 1,
            '(' => paren += 1,
            ')' => paren -= 1,
            ',' if angle == 0 && paren == 0 => {
                args.push(input[start..index].trim());
                start = index + ch.len_utf8();
            }
            _ => {}
        }
    }

    let last = input[start..].trim();
    if !last.is_empty() {
        args.push(last);
    }

    args
}

pub fn strip_generic(input: &str) -> Option<(&str, &str)> {
    let (name, args) = input.split_once(":<")?;
    (args.ends_with('>')).then_some((name, &args[..args.len() - 1]))
}
