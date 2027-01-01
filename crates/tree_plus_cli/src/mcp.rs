//! Newline-delimited JSON-RPC, with a fixed scan scope chosen by the operator.
use crate::{agent, graph, VERSION};
use serde_json::{json, Value};
use std::io::{self, BufRead, Read, Write};
use tree_plus_core::{config::Output, from_seeds, TreePlusConfig};

const TOOLS: [(&str, &str); 5] = [
    ("repository_map", "List files and named declarations"),
    ("rank", "Rank declarations matching query text"),
    ("references", "List possible references to a symbol"),
    ("calls", "List possible calls to local symbols"),
    (
        "impact",
        "Trace possible direct and indirect users of a symbol",
    ),
];

#[derive(serde::Deserialize, Default)]
#[serde(deny_unknown_fields)]
struct Arguments {
    query: Option<String>,
    budget: Option<usize>,
}

fn dispatch(v: &Value, paths: &[String], config: &TreePlusConfig) -> Result<Value, i32> {
    if v["jsonrpc"] != "2.0" {
        return Err(-32600);
    }
    let params = &v["params"];
    match v["method"].as_str().ok_or(-32600)? {
        "initialize" => {
            let version = params["protocolVersion"]
                .as_str()
                .filter(|s| {
                    matches!(
                        *s,
                        "2024-11-05" | "2025-03-26" | "2025-06-18" | "2025-11-25"
                    )
                })
                .unwrap_or("2025-11-25");
            Ok(
                json!({"protocolVersion":version,"capabilities":{"tools":{}},"serverInfo":{"name":"tree_plus","version":VERSION}}),
            )
        }
        "ping" => Ok(json!({})),
        "tools/list" => {
            let tools:Vec<_>=TOOLS.iter().map(|&(name,description)|{
                let mut schema=json!({"type":"object","additionalProperties":false,"properties":{"budget":{"type":"integer","minimum":1,"maximum":32000}}});
                if !matches!(name,"repository_map"|"calls"){
                    schema["properties"]["query"]=json!({"type":"string","minLength":1,"maxLength":256});
                    schema["required"]=json!(["query"]);
                }
                json!({"name":name,"description":description,"inputSchema":schema,"annotations":{"readOnlyHint":true}})
            }).collect();
            Ok(json!({"tools":tools}))
        }
        "tools/call" => {
            let args: Arguments = match params.get("arguments") {
                None => Default::default(),
                Some(a) => serde_json::from_value(a.clone()).map_err(|_| -32602)?,
            };
            let budget = args.budget.unwrap_or(4000);
            if !(1..=32000).contains(&budget)
                || args
                    .query
                    .as_ref()
                    .is_some_and(|q| q.is_empty() || q.chars().count() > 256)
            {
                return Err(-32602);
            }
            let query = match (params["name"].as_str(), args.query.as_deref()) {
                (Some("repository_map"), None) => None,
                (Some("rank"), Some(q)) => Some(graph::Query::Rank(q)),
                (Some("references"), Some(q)) => Some(graph::Query::References(q)),
                (Some("calls"), None) => Some(graph::Query::Calls),
                (Some("impact"), Some(q)) => Some(graph::Query::Impact(q)),
                _ => return Err(-32602),
            };
            let mut config = config.clone();
            config.output = Output::Json;
            config.outline.names = true;
            config.lean.names = true;
            let root = from_seeds(paths, &config);
            let mut buf = Vec::new();
            if let Some(query) = query {
                let rows = graph::records(&root, query).map_err(|_| -32603)?;
                graph::render(rows, &config, Some(budget), false, &mut buf)
            } else {
                agent::render(&root, &config, Some(budget), &mut buf)
            }
            .map_err(|_| -32603)?;
            Ok(json!({"content":[{"type":"text","text":String::from_utf8_lossy(&buf)}]}))
        }
        _ => Err(-32601),
    }
}

pub fn serve(paths: &[String], config: &TreePlusConfig, out: &mut impl Write) -> io::Result<()> {
    let mut input = io::stdin().lock();
    loop {
        let mut line = Vec::new();
        if (&mut input).take(65537).read_until(b'\n', &mut line)? == 0 {
            return Ok(());
        }
        if line.len() > 65536 {
            return Err(io::Error::other("MCP message exceeds 64 KiB"));
        }
        let mut id = Value::Null;
        let result = match serde_json::from_slice::<Value>(&line) {
            Ok(v) => {
                if v.get("id").is_none() && v["method"].is_string() {
                    continue;
                }
                id = v["id"].clone();
                dispatch(&v, paths, config)
            }
            Err(_) => Err(-32700),
        };
        let response = match result {
            Ok(result) => json!({"jsonrpc":"2.0","id":id,"result":result}),
            Err(code) => json!({"jsonrpc":"2.0","id":id,"error":{"code":code,"message":match code{
                -32700=>"Parse error",-32600=>"Invalid request",-32601=>"Method not found",-32602=>"Invalid params",_=>"Internal error"
            }}}),
        };
        serde_json::to_writer(&mut *out, &response)?;
        writeln!(out)?;
        out.flush()?;
    }
}
