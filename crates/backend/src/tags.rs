pub fn unquote_tag_arg(arg: &str) -> &str {
    arg.strip_prefix('"')
        .and_then(|x| x.strip_suffix('"'))
        .unwrap_or(arg)
}

fn tag_alias<'a>(
    tags: impl IntoIterator<Item = (&'a str, &'a [String])>,
    key: &str,
) -> Option<String> {
    for (name, args) in tags {
        if name == key
            && let Some(arg) = args.first()
        {
            return Some(unquote_tag_arg(arg).to_string());
        }

        if name == "tag"
            && args.first().is_some_and(|arg| unquote_tag_arg(arg) == key)
            && let Some(arg) = args.get(1)
        {
            return Some(unquote_tag_arg(arg).to_string());
        }
    }

    None
}

pub fn json_tag_name<'a>(
    tags: impl IntoIterator<Item = (&'a str, &'a [String])>,
) -> Option<String> {
    tag_alias(tags, "json")
}

pub fn sql_tag_name<'a>(tags: impl IntoIterator<Item = (&'a str, &'a [String])>) -> Option<String> {
    tag_alias(tags, "sql")
}
