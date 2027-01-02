//! Compare a local artifact with the active Playground project. Never infer
//! that a file has passed Lean from its contents or from a matching snapshot.

use super::{Grammar, Project, arguments};
use serde::Serialize;
use serde_json::Value;

pub const MAX_BYTES: usize = 4 * 1024 * 1024;

#[derive(Serialize)]
pub struct Inspection {
    pub title: String,
    pub summary: String,
    pub details: Vec<(String, String)>,
    pub scope: &'static str,
}

pub fn inspect(source: &str, level: Option<&str>, document: &str) -> Result<Inspection, String> {
    if document.len() > MAX_BYTES {
        return Err("Use a certificate up to 4 MiB.".into());
    }
    let records: Vec<(String, Value)> =
        serde_json::from_str(document.trim_start_matches('\u{feff}'))
            .map_err(|e| format!("Expected a single certificate document. {e}"))?;
    let mut records = records.into_iter();
    let Some((key, version)) = records.next() else {
        return Err("Empty certificate.".into());
    };
    if key != "version" {
        return Err("Missing certificate version.".into());
    }
    if version.as_u64() != Some(Grammar::CERTIFICATE_VERSION) {
        return Err(format!(
            "Expected a version {} generator certificate from --emit-certificate.",
            Grammar::CERTIFICATE_VERSION
        ));
    }
    generator(source, level, records)
}

type Records = std::vec::IntoIter<(String, Value)>;

fn take(records: &mut Records, key: &str) -> Result<Value, String> {
    records
        .next()
        .filter(|(k, _)| k == key)
        .map(|(_, v)| v)
        .ok_or_else(|| format!("Expected the {key} record. Use a complete certificate."))
}

fn fields(payload: &Value, keys: &[&str]) -> bool {
    keys.iter().all(|key| payload.get(*key).is_some())
}

// Only inspect the envelope, the linked table snapshots and the final
// generator facts. The Lean verifier owns pass replay and encoding validation.
fn generator(
    source: &str,
    level: Option<&str>,
    mut records: Records,
) -> Result<Inspection, String> {
    let header = take(&mut records, "generator")?;
    let optimized = header["optimized"]
        .as_bool()
        .ok_or("Missing optimization flag.")?;
    let level = level.unwrap_or(if optimized { "balanced" } else { "none" });
    let project = Project::build_table(arguments(source)?, level.parse()?)?;
    let grammar = &project.grammar;
    if header != grammar.certificate_header() {
        return Err(format!(
            "Final grammar snapshot differs at {level}. Check the grammar, build options and generator revision."
        ));
    }
    if records
        .as_slice()
        .first()
        .is_some_and(|(k, _)| k == "emptySets")
    {
        let source = take(&mut records, "emptySets")?;
        if !fields(
            &source,
            &[
                "ir",
                "starts",
                "tokenType",
                "tokenBoxed",
                "localMerge",
                "terminals",
            ],
        ) {
            return Err("Malformed empty terminal set record.".into());
        }
    }
    if optimized {
        for key in ["values", "grammar", "values"] {
            let payload = take(&mut records, key)?;
            if (key == "values" && !payload.as_array().is_some_and(|a| a.len() == 2))
                || (key == "grammar"
                    && (!fields(
                        &payload,
                        &["source", "output", "changes", "roots", "tokenType"],
                    ) || payload["lr"] != header["lr"]))
            {
                return Err(format!("Malformed {key} record."));
            }
        }
    }
    for (key, required) in [
        (
            "normalization",
            &["expanded", "choices", "prior", "source", "target"][..],
        ),
        ("early", &["bypassed", "raw"][..]),
    ] {
        let payload = take(&mut records, key)?;
        if !fields(&payload, required) || (key == "normalization" && payload["lr"] != header["lr"])
        {
            return Err(format!("Malformed {key} record."));
        }
    }
    let mut details = vec![(
        "Final grammar".into(),
        format!("{} productions · {level}", grammar.builder.rules.len()),
    )];
    if records
        .as_slice()
        .first()
        .is_some_and(|(k, _)| k == "ambiguities")
    {
        let evidence = take(&mut records, "ambiguities")?;
        let Some([Value::Array(sites), Value::Array(runs)]) =
            evidence.as_array().map(Vec::as_slice)
        else {
            return Err("Malformed ambiguity evidence.".into());
        };
        if sites.is_empty() || sites.len() != runs.len() {
            return Err("Incomplete ambiguity evidence.".into());
        }
        details.push(("Ambiguity witnesses".into(), sites.len().to_string()));
    }
    let mut previous = None;
    // Lookahead merging adds one table and a guard record after compression.
    // Inspect the envelope here. Lean validates the guard sets themselves.
    let merged = optimized && records.as_slice().iter().any(|(key, _)| key == "guards");
    let passes: &[&str] = if merged {
        &["Prune", "Minimize", "Merge", "Compress"]
    } else if optimized {
        &["Prune", "Minimize", "Compress"]
    } else {
        &["Prune"]
    };
    for &pass in passes {
        let mut table = take(&mut records, "table")?;
        let input = table["input"].as_array().ok_or("Missing input states.")?;
        let output = table["output"].as_array().ok_or("Missing output states.")?;
        let image = table["image"].as_array().ok_or("Missing state map.")?;
        if table["pass"] != pass
            || input.is_empty()
            || output.is_empty()
            || image.len() != input.len()
        {
            return Err(format!("Missing or malformed {pass} table."));
        }
        if previous
            .as_ref()
            .is_some_and(|prior| prior != &table["input"])
        {
            return Err(format!(
                "The {pass} input differs from the preceding table."
            ));
        }
        details.push((
            pass.into(),
            format!("{} → {} states", input.len(), output.len()),
        ));
        previous = Some(table["output"].take());
    }
    if merged {
        let guards = take(&mut records, "guards")?;
        // EOF is always planned. An EOF-only merge has two empty lists.
        let (Some(planned), Some(seeds), Some(cells)) = (
            guards["planned"].as_bool(),
            guards["seeds"].as_array(),
            guards["cells"].as_array(),
        ) else {
            return Err("Malformed lookahead guards.".into());
        };
        if planned == seeds.is_empty() || planned == cells.is_empty() {
            return Err("Malformed lookahead guards.".into());
        }
    }
    // Compact rows are a projection of the last ordinary table. Keep that
    // table connected to the encoding and leave cell replay to Lean.
    let packing = grammar.certificate_packing();
    if packing == "counted" {
        let plan = take(&mut records, "counted")?;
        let rows = grammar.states.len();
        let count = plan["count"]
            .as_u64()
            .filter(|&n| n > 0 && n < rows as u64)
            .ok_or("Invalid counted row count.")? as usize;
        let starts = header["final"]["starts"]
            .as_array()
            .ok_or("Missing start list.")?;
        let width = grammar.terminal_classes.len() + 2 + starts.len();
        if plan["image"].as_array().map(Vec::len) != Some(rows)
            || plan["actions"].as_array().map(Vec::len) != Some(count * width)
            || plan["gotos"].as_array().map(Vec::len) != Some(count * grammar.nonterminals.len())
            || !plan["accepting"].is_array()
            || !plan["fields"].as_array().is_some_and(|v| !v.is_empty())
        {
            return Err("Malformed counted repetition.".into());
        }
        details.push((
            "Counted repetition".into(),
            format!("{rows} → {count} states"),
        ));
    }
    let encoding = take(&mut records, "encoding")?;
    if !fields(
        &encoding,
        &[
            "source",
            "chains",
            "continuation",
            "defaults",
            "direct",
            "flat",
            "hasContinuation",
            "hasDefaults",
            "lengths",
            "names",
            "ntWidth",
            "packing",
            "steps",
            "width",
        ],
    ) {
        return Err("Incomplete encoding record.".into());
    }
    if records.next().is_some()
        || previous.as_ref() != encoding.get("source").and_then(|s| s.get("states"))
    {
        return Err("The final table and encoding input are disconnected.".into());
    }
    let actual = grammar.certificate_table_source();
    if actual != encoding["source"] {
        let claimed = &encoding["source"]["states"];
        if let Some(i) = actual["states"]
            .as_array()
            .unwrap()
            .iter()
            .enumerate()
            .find_map(|(i, r)| (r != &claimed[i]).then_some(i))
        {
            return Err(format!("Final LR state {i} differs at {level}."));
        }
        return Err(format!(
            "Table dimensions or production metadata differ at {level}."
        ));
    }
    if encoding["packing"] != packing {
        return Err(format!(
            "Packing differs at {level}. Expected {packing}. Select the level used to generate the certificate."
        ));
    }
    details.push(("Packing".into(), packing.into()));
    Ok(Inspection {
        title: format!("Generator certificate · v{}", Grammar::CERTIFICATE_VERSION),
        summary: format!(
            "Final grammar and {} LR states match the {level} build. Multiple levels can share these snapshots.",
            grammar.states.len()
        ),
        details,
        scope: "Lean not run on this file. Pass correctness, packed bytes, source identity and parser execution remain unchecked.",
    })
}
