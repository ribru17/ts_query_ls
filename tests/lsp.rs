#[cfg(test)]
mod test {
    use std::{
        io::{BufRead, BufReader, Write},
        process::{Command, Stdio},
    };

    use rstest::rstest;
    use serde_json::{Value, json};

    fn send(stdin: &mut impl Write, msg: &Value) {
        let body = msg.to_string();
        write!(stdin, "Content-Length: {}\r\n\r\n{}", body.len(), body).unwrap();
        stdin.flush().unwrap();
    }

    fn recv(reader: &mut impl BufRead) -> Value {
        let mut len = None;
        loop {
            let mut line = String::new();
            reader.read_line(&mut line).unwrap();
            let line = line.trim_end();
            if line.is_empty() {
                break; // end of headers (or EOF, which will fail below)
            }
            if let Some(v) = line.strip_prefix("Content-Length: ") {
                len = Some(v.parse::<usize>().unwrap());
            }
        }
        let mut buf = vec![0; len.expect("server closed stdout / no Content-Length")];
        reader.read_exact(&mut buf).unwrap();
        serde_json::from_slice(&buf).unwrap()
    }

    /// Skip any server->client notifications/requests (e.g. window/logMessage)
    /// until the response with the given id arrives.
    fn recv_response(reader: &mut impl BufRead, id: i64) -> Value {
        loop {
            let msg = recv(reader);
            if msg.get("method").is_none() && msg.get("id") == Some(&json!(id)) {
                return msg;
            }
        }
    }

    struct TestInput {
        shutdown: bool,
        exit_code: i32,
    }

    #[rstest]
    #[case(TestInput { shutdown: false, exit_code: 1 })]
    #[case(TestInput { shutdown: true, exit_code: 0 })]
    fn graceful_shutdown(
        #[case] TestInput {
            shutdown,
            exit_code,
        }: TestInput,
    ) {
        // Arrange

        use std::time::{Duration, Instant};
        let bin_path = env!("CARGO_BIN_EXE_ts_query_ls");

        // Act
        let mut child = Command::new(bin_path)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("failed to spawn binary");
        let mut stdin = child.stdin.take().expect("failed to open child stdin");
        let mut stdout = BufReader::new(child.stdout.take().unwrap());
        // "initialize"
        send(
            &mut stdin,
            &json!({
                "jsonrpc": "2.0", "id": 1, "method": "initialize",
                "params": { "processId": null, "rootUri": null, "capabilities": {} }
            }),
        );
        let init = recv_response(&mut stdout, 1);
        assert!(init.get("result").is_some(), "initialize failed: {init}");
        // "initialized"
        send(
            &mut stdin,
            &json!({
                "jsonrpc": "2.0", "method": "initialized", "params": {}
            }),
        );
        if shutdown {
            // "shutdown"
            send(
                &mut stdin,
                &json!({ "jsonrpc": "2.0", "id": 2, "method": "shutdown" }),
            );
            let shutdown = recv_response(&mut stdout, 2);
            assert_eq!(
                shutdown.get("result"),
                Some(&Value::Null),
                "shutdown failed: {shutdown}"
            );
        }
        // "exit"
        send(&mut stdin, &json!({ "jsonrpc": "2.0", "method": "exit" }));

        // Assert
        let deadline = Instant::now() + Duration::from_secs(2);
        let status = loop {
            if let Some(status) = child.try_wait().expect("failed to poll child process") {
                break status;
            }
            if Instant::now() >= deadline {
                let _ = child.kill();
                let _ = child.wait();
                panic!("ts_query_ls did not exit within 2s");
            }
            std::thread::sleep(Duration::from_millis(20));
        };
        assert_eq!(
            status.code(),
            Some(exit_code),
            "server exited with {status}"
        );
    }
}
