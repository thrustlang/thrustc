use serde_json::Value;
use std::io::Write;

fn diagnostics(text: &str) -> Vec<Value> {
    self::diagnostics_with_options(text, serde_json::json!({}))
}

fn diagnostics_with_options(text: &str, initialization_options: Value) -> Vec<Value> {
    let test_id: u128 = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|duration| duration.as_nanos())
        .unwrap_or_default();
    let test_root: std::path::PathBuf = std::env::temp_dir().join(format!(
        "thrustc_lsp_diagnostics_test_{}_{}",
        std::process::id(),
        test_id
    ));
    let temp_home: std::path::PathBuf = test_root.join("home");
    let document_path: std::path::PathBuf = test_root.join("main.thrust");

    std::fs::create_dir_all(&temp_home).unwrap();

    let uri: String = format!("file://{}", document_path.display());
    let messages: [Value; 2] = [
        serde_json::json!({
            "jsonrpc": "2.0",
            "id": 1,
            "method": "initialize",
            "params": {
                "initializationOptions": initialization_options
            }
        }),
        serde_json::json!({
            "jsonrpc": "2.0",
            "method": "textDocument/didOpen",
            "params": {
                "textDocument": {
                    "uri": uri,
                    "languageId": "thrust",
                    "version": 1,
                    "text": text
                }
            }
        }),
    ];
    let mut input: Vec<u8> = Vec::with_capacity(4096);

    for message in messages {
        let body: String = message.to_string();
        let header: String = format!("Content-Length: {}\r\n\r\n", body.len());

        input.write_all(header.as_bytes()).unwrap();
        input.write_all(body.as_bytes()).unwrap();
    }

    let mut output = std::process::Command::new(env!("CARGO_BIN_EXE_thrustc_lsp"))
        .env("HOME", &temp_home)
        .env("APPDATA", &temp_home)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .unwrap();

    output.stdin.as_mut().unwrap().write_all(&input).unwrap();

    let output: std::process::Output = output.wait_with_output().unwrap();

    assert!(
        output.status.success(),
        "thrustc_lsp failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    let mut rest: &[u8] = &output.stdout;

    while !rest.is_empty() {
        let Some(header_end) = rest.windows(4).position(|window| window == b"\r\n\r\n") else {
            break;
        };
        let headers: String = String::from_utf8_lossy(&rest[..header_end]).into_owned();
        let mut content_length: Option<usize> = None;

        for line in headers.lines() {
            let Some((name, value)) = line.split_once(':') else {
                continue;
            };

            if !name.eq_ignore_ascii_case("content-length") {
                continue;
            }

            content_length = value.trim().parse::<usize>().ok();
            break;
        }

        let Some(content_length) = content_length else {
            break;
        };
        let body_start: usize = header_end.saturating_add(4);
        let body_end: usize = body_start.saturating_add(content_length);

        if body_end > rest.len() {
            break;
        }

        let body: &[u8] = &rest[body_start..body_end];
        let response: Value = serde_json::from_slice(body).unwrap();

        if response.get("method").and_then(Value::as_str) == Some("textDocument/publishDiagnostics")
        {
            std::fs::remove_dir_all(&test_root).ok();

            return response
                .get("params")
                .and_then(|params| params.get("diagnostics"))
                .and_then(Value::as_array)
                .cloned()
                .unwrap_or_default();
        }

        rest = &rest[body_end..];
    }

    std::fs::remove_dir_all(&test_root).ok();

    panic!("diagnostics notification was not returned");
}

#[test]
fn valid_document_has_no_diagnostics() {
    let diagnostics: Vec<Value> = self::diagnostics("fn main() s32 {\n    return 0;\n}\n");

    assert!(diagnostics.is_empty());
}

#[test]
fn parser_error_publishes_compiler_diagnostic() {
    let diagnostics: Vec<Value> = self::diagnostics("fn main() s32 {\n    return 0\n}\n");

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("source").and_then(Value::as_str) == Some("thrustc")
            && diagnostic.get("severity").and_then(Value::as_u64) == Some(1)
    }));
}

#[test]
fn lexer_error_publishes_compiler_diagnostic() {
    let diagnostics: Vec<Value> =
        self::diagnostics("fn main() s32 {\n    var text: CString = \"open;\n}\n");

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("source").and_then(Value::as_str) == Some("thrustc")
            && diagnostic.get("severity").and_then(Value::as_u64) == Some(1)
    }));
}

#[test]
fn lexer_accepts_u64_max_literal() {
    let diagnostics: Vec<Value> = self::diagnostics(
        "fn main() s32 @public {\n    var value: u64 = 0xFFFFFFFFFFFFFFFF;\n    return 0;\n}\n",
    );

    assert!(diagnostics.is_empty());
}

#[test]
fn lexer_reports_u64_literal_overflow() {
    let diagnostics: Vec<Value> = self::diagnostics(
        "fn main() s32 @public {\n    var value: u64 = 0x10000000000000000;\n    return 0;\n}\n",
    );

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("source").and_then(Value::as_str) == Some("thrustc")
            && diagnostic.get("code").and_then(Value::as_str) == Some("E0001")
    }));
}

#[test]
fn lexer_accepts_u64_max_decimal_literal() {
    let diagnostics: Vec<Value> = self::diagnostics(
        "fn main() s32 @public {\n    var value: u64 = 18446744073709551615;\n    return 0;\n}\n",
    );

    assert!(diagnostics.is_empty());
}

#[test]
fn lexer_accepts_u64_max_binary_literal() {
    let diagnostics: Vec<Value> = self::diagnostics(
        "fn main() s32 @public {\n    var value: u64 = 0b1111111111111111111111111111111111111111111111111111111111111111;\n    return 0;\n}\n",
    );

    assert!(diagnostics.is_empty());
}

#[test]
fn lexer_accepts_u64_max_octal_literal() {
    let diagnostics: Vec<Value> = self::diagnostics(
        "fn main() s32 @public {\n    var value: u64 = 0o1777777777777777777777;\n    return 0;\n}\n",
    );

    assert!(diagnostics.is_empty());
}

#[test]
fn lexer_reports_u64_decimal_literal_overflow() {
    let diagnostics: Vec<Value> = self::diagnostics(
        "fn main() s32 @public {\n    var value: u64 = 18446744073709551616;\n    return 0;\n}\n",
    );

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("source").and_then(Value::as_str) == Some("thrustc")
            && diagnostic.get("code").and_then(Value::as_str) == Some("E0001")
    }));
}

#[test]
fn lexer_reports_unterminated_block_comment() {
    let diagnostics: Vec<Value> = self::diagnostics("fn main() s32 {\n    /*\n    return 0;\n}\n");

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("source").and_then(Value::as_str) == Some("thrustc")
            && diagnostic.get("severity").and_then(Value::as_u64) == Some(1)
    }));
}

#[test]
fn lexer_reports_unterminated_character() {
    let diagnostics: Vec<Value> =
        self::diagnostics("fn main() s32 {\n    var letter: char = 'a;\n}\n");

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("source").and_then(Value::as_str) == Some("thrustc")
            && diagnostic.get("severity").and_then(Value::as_u64) == Some(1)
    }));
}

#[test]
fn parser_reports_extra_closing_brace() {
    let diagnostics: Vec<Value> = self::diagnostics("fn main() s32 {\n    return 0;\n}\n}\n");

    assert!(
        diagnostics
            .iter()
            .any(|diagnostic| { diagnostic.get("severity").and_then(Value::as_u64) == Some(1) })
    );
}

#[test]
fn parser_reports_unclosed_function_block() {
    let diagnostics: Vec<Value> = self::diagnostics("fn main() s32 {\n    return 0;\n");

    assert!(
        diagnostics
            .iter()
            .any(|diagnostic| { diagnostic.get("severity").and_then(Value::as_u64) == Some(1) })
    );
}

#[test]
fn diagnostics_accept_braces_inside_string() {
    let diagnostics: Vec<Value> = self::diagnostics(
        "fn main() s32 {\n    var text: CString = \"{}[]()\";\n    return 0;\n}\n",
    );

    assert!(diagnostics.is_empty());
}

#[test]
fn diagnostics_accept_braces_inside_line_comment() {
    let diagnostics: Vec<Value> =
        self::diagnostics("fn main() s32 {\n    // }]) fake delimiters\n    return 0;\n}\n");

    assert!(diagnostics.is_empty());
}

#[test]
fn diagnostics_accept_braces_inside_block_comment() {
    let diagnostics: Vec<Value> =
        self::diagnostics("fn main() s32 {\n    /* }]) fake delimiters */\n    return 0;\n}\n");

    assert!(diagnostics.is_empty());
}

#[test]
fn stable_simd_attribute_reports_unstable_feature() {
    let diagnostics: Vec<Value> =
        self::diagnostics("fn main() s32 @simd {\n    return 0;\n}\n");

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("code").and_then(Value::as_str) == Some("E0001")
    }));
}

#[test]
fn stable_std_simd_import_reports_unstable_feature() {
    let diagnostics: Vec<Value> =
        self::diagnostics("import std::simd::x86_64;\n\nfn main() s32 {\n    return 0;\n}\n");

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("code").and_then(Value::as_str) == Some("E0001")
    }));
}

#[test]
fn unstable_simd_without_cpu_features_reports_e0060() {
    let options: Value = serde_json::json!({
        "mode": "unstable",
        "cpuFeatures": ""
    });
    let diagnostics: Vec<Value> = self::diagnostics_with_options(
        "fn main() s32 @simd {\n    return 0;\n}\n",
        options,
    );

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("code").and_then(Value::as_str) == Some("E0060")
    }));
}

#[test]
fn unstable_simd_with_cpu_features_omits_e0060() {
    let options: Value = serde_json::json!({
        "mode": "unstable",
        "cpu": "haswell",
        "cpuFeatures": "+sse2,+avx"
    });
    let diagnostics: Vec<Value> = self::diagnostics_with_options(
        "fn main() s32 @simd {\n    return 0;\n}\n",
        options,
    );

    assert!(!diagnostics.iter().any(|diagnostic| {
        diagnostic.get("code").and_then(Value::as_str) == Some("E0060")
    }));
}

#[test]
fn unstable_variadic_simd_reports_e0061() {
    let options: Value = serde_json::json!({
        "mode": "unstable",
        "cpuFeatures": "+sse2,+avx"
    });
    let diagnostics: Vec<Value> = self::diagnostics_with_options(
        "fn forward(value: NativeVector[f32; 4]) void @public @arbitraryArgs @noArgCount {\n}\n",
        options,
    );

    assert!(diagnostics.iter().any(|diagnostic| {
        diagnostic.get("code").and_then(Value::as_str) == Some("E0061")
    }));
}
