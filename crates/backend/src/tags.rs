pub fn unquote_tag_arg(arg: &str) -> &str {
    arg.strip_prefix('"')
        .and_then(|x| x.strip_suffix('"'))
        .unwrap_or(arg)
}

pub fn json_tag_name<'a>(
    tags: impl IntoIterator<Item = (&'a str, &'a [String])>,
) -> Option<String> {
    for (name, args) in tags {
        if name == "json"
            && let Some(arg) = args.first()
        {
            return Some(unquote_tag_arg(arg).to_string());
        }

        if name == "tag"
            && args
                .first()
                .is_some_and(|arg| unquote_tag_arg(arg) == "json")
            && let Some(arg) = args.get(1)
        {
            return Some(unquote_tag_arg(arg).to_string());
        }
    }

    None
}
