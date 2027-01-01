//! Locate manifest keys with the grammar. Never print arbitrary configuration values.
use super::{
    declarations::{make, text},
    parse, ExtractError,
};
use crate::extract::outline::{Import, Outline};
use tree_sitter::Node;

fn clean<'a>(n: Node, s: &'a str) -> &'a str {
    text(n, s).trim_matches(['"', '\''])
}

pub fn extract(ext: &str, s: &str) -> Result<Outline, ExtractError> {
    let (language, grammar) = match ext {
        ".toml" => ("toml", tree_sitter_toml_ng::LANGUAGE),
        ".json" => ("json", tree_sitter_json::LANGUAGE),
        _ => ("yaml", tree_sitter_yaml::LANGUAGE),
    };
    let tree = parse(s, &grammar.into())?;
    let root = tree.root_node();
    let mut out = Outline {
        language: language.into(),
        recovered: root.has_error(),
        error_line: super::error_line(root),
        ..Default::default()
    };
    let mut stack = vec![(root, None::<usize>)];
    while let Some((n, parent)) = stack.pop() {
        let mut owner = parent;
        let mut next = n;
        let section = parent.map_or("", |i| out.declarations[i].name.as_str());
        match n.kind() {
            "table" | "table_array_element" => {
                if let Some(key) = n.named_child(0) {
                    let name = text(key, s);
                    let mut d = make(n, "section", name, format!("[{name}]"), true);
                    // A TOML table can include blank lines before the next table.
                    d.end_line =
                        d.start_line + text(n, s).trim_end().lines().count().saturating_sub(1);
                    owner = Some(out.declarations.len());
                    out.declarations.push(d);
                }
            }
            "pair" | "block_mapping_pair" | "flow_pair" => {
                let Some(key) = n.child_by_field_name("key").or_else(|| n.named_child(0)) else {
                    continue;
                };
                let name = clean(key, s);
                let value = n.child_by_field_name("value").or_else(|| n.named_child(1));
                let dependency = matches!(
                    section.rsplit('.').next(),
                    Some(
                        "dependencies"
                            | "devDependencies"
                            | "peerDependencies"
                            | "optionalDependencies"
                            | "dev-dependencies"
                            | "build-dependencies"
                    )
                );
                let kind = if dependency {
                    "dependency"
                } else {
                    match section {
                        "jobs" => "job",
                        "scripts" | "project.scripts" => "script",
                        "paths" => "endpoint",
                        _ => "key",
                    }
                };
                let mut signature = name.to_owned();
                if let Some(v) = value {
                    if matches!(
                        name,
                        "name"
                            | "version"
                            | "title"
                            | "kind"
                            | "apiVersion"
                            | "openapi"
                            | "description"
                            | "license"
                            | "uses"
                    ) && !dependency
                        && v.start_position().row == v.end_position().row
                    {
                        signature = format!("{name}: {}", text(v, s));
                    }
                }
                let mut d = make(n, kind, name, signature, true);
                if dependency || name == "uses" {
                    let module = if dependency {
                        name
                    } else {
                        value.map(|v| clean(v, s)).unwrap_or("")
                    };
                    out.imports.push(Import {
                        module: module.into(),
                        start_line: d.start_line,
                        end_line: d.end_line,
                        target: None,
                    });
                }
                d.parent = parent;
                owner = Some(out.declarations.len());
                out.declarations.push(d);
                if matches!(
                    name,
                    "scripts"
                        | "dependencies"
                        | "devDependencies"
                        | "optionalDependencies"
                        | "peerDependencies"
                        | "jobs"
                        | "steps"
                        | "paths"
                        | "metadata"
                        | "resources"
                        | "info"
                        | "methods"
                        | "params"
                        | "properties"
                ) || kind == "job"
                {
                    if let Some(v) = value {
                        next = v
                    } else {
                        continue;
                    }
                } else {
                    continue;
                }
            }
            "string" if section == "dependencies" && language == "toml" => {
                let name = clean(n, s)
                    .split([' ', '=', '[', '<', '>', '!', '~', ';'])
                    .next()
                    .unwrap_or("");
                let mut d = make(n, "dependency", name, name.into(), true);
                d.parent = parent;
                out.imports.push(Import {
                    module: name.into(),
                    start_line: d.start_line,
                    end_line: d.end_line,
                    target: None,
                });
                out.declarations.push(d);
                continue;
            }
            "string" | "comment" | "plain_scalar" => continue,
            _ => {}
        }
        let at = stack.len();
        stack.extend(next.named_children(&mut next.walk()).map(|c| (c, owner)));
        stack[at..].reverse();
    }
    Ok(out)
}

/// Give selected infrastructure manifests semantic names without emitting values
/// from unrelated configuration fields. Keep ordinary keys and their parents.
pub fn extract_file(ext: &str, file: &str, s: &str) -> Result<Outline, ExtractError> {
    let mut out = extract(ext, s)?;
    if out.language != "yaml" {
        return Ok(out);
    }
    let mut resource_kind = None;
    let mut api = false;
    for index in 0..out.declarations.len() {
        let (before, rest) = out.declarations.split_at_mut(index);
        let d = &mut rest[0];
        let section = d.parent.map(|p| before[p].name.as_str());
        if section.is_none() && d.name == "apiVersion" {
            api = true;
            resource_kind = None;
        }
        if section.is_none() && d.name == "kind" {
            resource_kind = d
                .signature
                .strip_prefix("kind: ")
                .map(|s| s.trim_matches(['"', '\'']).to_owned());
        }
        if file.eq_ignore_ascii_case("Pulumi.yaml") && section == Some("resources") {
            d.kind = "resource".into();
            out.language = "pulumi".into();
        }
        if d.name != "name" {
            continue;
        }
        let Some(name) = d
            .signature
            .strip_prefix("name: ")
            .map(|v| v.trim_matches(['"', '\'']).to_string())
        else {
            continue;
        };
        if section.is_none() && file.eq_ignore_ascii_case("Chart.yaml") {
            d.kind = "chart".into();
            out.language = "helm".into();
        } else if api && section == Some("metadata") && resource_kind.is_some() {
            d.kind = resource_kind.take().unwrap();
            out.language = "kubernetes".into();
        } else {
            continue;
        }
        d.signature = format!("{} {name}", d.kind);
        d.name = name;
    }
    Ok(out)
}
