//! A fixed worker for an existing queue. Prepare the operator's modules
//! once, then exchange one JSON request and result per line on stdio.

use std::io::{self, BufRead as _, Read as _, Write as _};

use hew_live::component::host::{Event, Host};

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    index: usize,
    label: String,
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<(), Box<dyn std::error::Error + Send + Sync>> {
    let host = Host::jobs()?;
    let policy = host.policy();
    let mut modules = Vec::new();
    for path in std::env::args_os().skip(1) {
        let mut bytes = Vec::new();
        std::fs::File::open(path)?
            .take((policy.max_component_bytes as u64).saturating_add(1))
            .read_to_end(&mut bytes)?;
        modules.push(host.prepare_job(&bytes)?);
    }
    if modules.is_empty() {
        return Err("supply at least one portable component".into());
    }
    let mut output = io::stdout().lock();
    writeln!(output, "ready")?;
    output.flush()?;
    let mut input = io::stdin().lock();
    let mut line = String::new();
    loop {
        line.clear();
        if input.by_ref().take(4097).read_line(&mut line)? == 0 {
            break;
        }
        if line.len() > 4096 {
            return Err("request exceeds 4096 bytes".into());
        }
        let job: Request = serde_json::from_str(&line)?;
        let module = modules.get(job.index).ok_or("unknown module index")?;
        let result = host
            .transform(
                module.clone(),
                Event {
                    source: "label".into(),
                    body: job.label,
                },
                policy.host_operation_timeout,
            )
            .await?;
        serde_json::to_writer(&mut output, &result)?;
        writeln!(output)?;
        output.flush()?;
    }
    Ok(())
}
