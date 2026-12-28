use serde_json::{json, Value};
use tokio::io::{AsyncBufReadExt, AsyncReadExt, AsyncWriteExt, BufReader, DuplexStream};

struct Editor {
    output: DuplexStream,
    input: BufReader<DuplexStream>,
}

impl Editor {
    async fn send(&mut self, message: Value) {
        let body = message.to_string();
        let message = format!("Content-Length: {}\r\n\r\n{body}", body.len());
        self.output.write_all(message.as_bytes()).await.unwrap();
    }

    async fn receive(&mut self) -> Value {
        let mut length = 0;
        loop {
            let mut line = String::new();
            self.input.read_line(&mut line).await.unwrap();
            if line.trim().is_empty() {
                break;
            }
            if let Some(value) = line.strip_prefix("Content-Length: ") {
                length = value.trim().parse().unwrap();
            }
        }
        let mut body = vec![0; length];
        self.input.read_exact(&mut body).await.unwrap();
        serde_json::from_slice(&body).unwrap()
    }
}

#[tokio::test]
async fn a_long_rename_shows_a_message_that_cancels_it() {
    let (service, socket) = crate::service(Vec::new());
    let analysis = std::sync::Arc::clone(&service.inner().analysis_jobs);
    let (output, stdin) = tokio::io::duplex(4096);
    let (stdout, input) = tokio::io::duplex(4096);
    tokio::spawn(tower_lsp_server::Server::new(stdin, stdout, socket).serve(service));
    let mut editor = Editor {
        output,
        input: BufReader::new(input),
    };
    editor
        .send(
            json!({"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {
                "capabilities": {"window": {"workDoneProgress": true}},
            }}),
        )
        .await;
    assert_eq!(editor.receive().await["id"], 1);

    // The rename waits for this lock, so it runs until it is cancelled.
    let _running = analysis.lock().await;
    for (id, method) in [
        (2, "window/workDoneProgress/cancel"),
        (3, "$/cancelRequest"),
    ] {
        editor
            .send(
                json!({"jsonrpc": "2.0", "id": id, "method": "textDocument/rename", "params": {
                    "textDocument": {"uri": "file:///main.hew"},
                    "position": {"line": 0, "character": 3},
                    "newName": "step",
                }}),
            )
            .await;
        let create = editor.receive().await;
        assert_eq!(create["method"], "window/workDoneProgress/create");
        let token = &create["params"]["token"];
        editor
            .send(json!({"jsonrpc": "2.0", "id": create["id"], "result": null}))
            .await;
        let begin = editor.receive().await;
        assert_eq!(begin["params"]["token"], *token);
        assert_eq!(begin["params"]["value"]["title"], "Renaming to `step`");
        assert_eq!(begin["params"]["value"]["cancellable"], true);

        let params = if id == 2 {
            json!({"token": token})
        } else {
            json!({"id": id})
        };
        editor
            .send(json!({"jsonrpc": "2.0", "method": method, "params": params}))
            .await;
        // The answer and the end of the message can arrive in either order.
        let last = [editor.receive().await, editor.receive().await];
        assert!(
            last.iter()
                .any(|it| it["id"] == id && it["error"]["code"] == -32800),
            "{last:?}"
        );
        assert!(
            last.iter()
                .any(|it| it["params"]["token"] == *token && it["params"]["value"]["kind"] == "end"),
            "{last:?}"
        );
    }
}
