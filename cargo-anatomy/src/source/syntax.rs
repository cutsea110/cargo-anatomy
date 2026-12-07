use cargo_metadata::Edition;
use proc_macro2::{Delimiter, Group, Ident, Spacing, TokenStream, TokenTree};
use syn::File;

pub(super) fn parse_file(source: &str, edition: Edition) -> syn::Result<File> {
    let mut error = match syn::parse_file(source) {
        Ok(file) => return Ok(file),
        Err(error) if matches!(edition, Edition::E2015 | Edition::E2018) => error,
        Err(error) => return Err(error),
    };

    let Some((mut tokens, shebang)) = lex_file(source) else {
        return Err(error);
    };
    // Syn parses a bare callable trait as a type path and stops at its arguments.
    // Retry at that location with an explicit dyn token, keeping the original spans.
    loop {
        let at = error.span().byte_range().start;
        let Some(rewritten) = explicit_dyn_at(tokens, at) else {
            return Err(error);
        };
        match syn::parse2::<File>(rewritten.clone()) {
            Ok(mut file) => {
                file.shebang = shebang;
                return Ok(file);
            }
            Err(next) if next.span().byte_range().start > at => {
                error = next;
                tokens = rewritten;
            }
            Err(_) => return Err(error),
        }
    }
}

fn lex_file(source: &str) -> Option<(TokenStream, Option<String>)> {
    // Match syn::parse_file's BOM and shebang handling to keep byte offsets comparable.
    let source = source.strip_prefix('\u{feff}').unwrap_or(source);
    let tokens = source.parse::<TokenStream>();
    if source.starts_with("#!") {
        let inner_attribute = tokens.as_ref().is_ok_and(|tokens| {
            matches!(
                tokens.clone().into_iter().nth(2),
                Some(TokenTree::Group(group)) if group.delimiter() == Delimiter::Bracket
            )
        });
        if !inner_attribute {
            let newline = source.find('\n')?;
            let (shebang, body) = source.split_at(newline);
            return Some((body.parse().ok()?, Some(shebang.to_owned())));
        }
    }
    Some((tokens.ok()?, None))
}

fn explicit_dyn_at(stream: TokenStream, at: usize) -> Option<TokenStream> {
    let mut tokens: Vec<_> = stream.into_iter().collect();
    let index = tokens
        .iter()
        .position(|token| token.span().byte_range().contains(&at))?;
    if let TokenTree::Group(group) = &tokens[index] {
        if group.span_open().byte_range().start < at {
            let nested = explicit_dyn_at(group.stream(), at)?;
            let mut replacement = Group::new(group.delimiter(), nested);
            replacement.set_span(group.span());
            tokens[index] = replacement.into();
            return Some(tokens.into_iter().collect());
        }
    }
    let arguments = if path_separator(&tokens, index) {
        // Syn can stop at the leading "::" of a higher-ranked absolute path.
        let length = tokens[index..]
            .iter()
            .take_while(|token| matches!(token, TokenTree::Ident(_)) || punct(token, ':'))
            .count();
        index + length
    } else {
        index
    };
    if !matches!(tokens.get(arguments), Some(TokenTree::Group(group)) if group.delimiter() == Delimiter::Parenthesis)
    {
        return None;
    }

    let bound = bound_start(&tokens, arguments)?;
    if arguments != index && !matches!(&tokens[bound], TokenTree::Ident(name) if name == "for") {
        return None;
    }
    let path: TokenStream = tokens[bound..arguments].iter().cloned().collect();
    syn::parse2::<syn::TraitBound>(path).ok()?;

    tokens.insert(bound, Ident::new("dyn", tokens[bound].span()).into());
    Some(tokens.into_iter().collect())
}

fn bound_start(tokens: &[TokenTree], arguments: usize) -> Option<usize> {
    let mut start = arguments.checked_sub(1)?;
    if !matches!(tokens[start], TokenTree::Ident(_)) {
        return None;
    }
    while start >= 2 && path_separator(tokens, start - 2) {
        start -= 2;
        if start == 0 || !matches!(tokens[start - 1], TokenTree::Ident(_)) {
            break;
        }
        start -= 1;
    }

    if start > 0 && punct(&tokens[start - 1], '>') {
        if let Some(angle) = tokens[..start].iter().rposition(|token| punct(token, '<')) {
            if angle > 0 && matches!(&tokens[angle - 1], TokenTree::Ident(ident) if ident == "for")
            {
                start = angle - 1;
            }
        }
    }
    Some(start)
}

fn path_separator(tokens: &[TokenTree], start: usize) -> bool {
    matches!(
        tokens.get(start..start + 2),
        Some([TokenTree::Punct(first), second])
            if first.as_char() == ':' && first.spacing() == Spacing::Joint && punct(second, ':')
    )
}

fn punct(token: &TokenTree, ch: char) -> bool {
    matches!(token, TokenTree::Punct(token) if token.as_char() == ch)
}

#[cfg(test)]
mod tests {
    use super::parse_file;
    use cargo_metadata::Edition;

    #[test]
    fn preserves_the_shebang_and_inner_attributes_in_legacy_sources() {
        let source = "\u{feff}#!/usr/bin/env -S rust-script\n#![allow(bare_trait_objects)]\n\
                      type Callback = Fn() + 'static;";
        let file = parse_file(source, Edition::E2015).unwrap();
        assert_eq!(
            file.shebang.as_deref(),
            Some("#!/usr/bin/env -S rust-script")
        );
        assert!(file.attrs[0].path().is_ident("allow"));
        assert!(
            matches!(&file.items[0], syn::Item::Type(item) if matches!(&*item.ty, syn::Type::TraitObject(_)))
        );
    }
}
