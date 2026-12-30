//! Framed JSON-RPC over stdio.

use std::io::{BufRead, Write};

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};

pub const PARSE_ERROR: i32 = -32700;
pub const INVALID_REQUEST: i32 = -32600;
pub const METHOD_NOT_FOUND: i32 = -32601;
pub const INVALID_PARAMS: i32 = -32602;
pub const INTERNAL_ERROR: i32 = -32603;
pub const REQUEST_CANCELLED: i32 = -32800;
pub const CONTENT_MODIFIED: i32 = -32801;
pub const SERVER_CANCELLED: i32 = -32802;
pub const REQUEST_FAILED: i32 = -32803;

/// Larger frames are refused rather than allocated.
const MAX_FRAME_BYTES: usize = 256 << 20;

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(untagged)]
pub enum Id {
    Number(i32),
    Text(String),
}

#[derive(Debug)]
pub enum Message {
    Request {
        id: Id,
        method: String,
        params: Value,
    },
    Notification {
        method: String,
        params: Value,
    },
    Response {
        id: Id,
        result: Result<Value, Value>,
    },
    /// A broken response. It answers nothing, and responses get no reply.
    Unusable,
}

/// Why a frame is not a message.
#[derive(Debug)]
pub struct Malformed {
    pub code: i32,
    pub message: &'static str,
}

/// Reads one frame. `None` at the end of input or of usable framing.
pub fn read_frame(input: &mut impl BufRead) -> Option<Vec<u8>> {
    let mut length = None;
    loop {
        let mut line = Vec::new();
        if input.read_until(b'\n', &mut line).ok()? == 0 {
            return None;
        }
        let line = String::from_utf8(line).ok()?;
        let line = line.trim_end();
        if line.is_empty() {
            break;
        }
        let (name, value) = line.split_once(':')?;
        if name.eq_ignore_ascii_case("content-length") {
            length = value.trim().parse::<usize>().ok();
        }
    }
    let length = length.filter(|length| *length <= MAX_FRAME_BYTES)?;
    let mut body = vec![0; length];
    input.read_exact(&mut body).ok()?;
    Some(body)
}

pub fn parse(body: &[u8]) -> Result<Message, Malformed> {
    let invalid = |message| Malformed { code: INVALID_REQUEST, message };
    let value: Value = serde_json::from_slice(body)
        .map_err(|_| Malformed { code: PARSE_ERROR, message: "invalid JSON" })?;
    let Value::Object(mut fields) = value else {
        return Err(invalid("a message must be an object"));
    };
    let is_response = !fields.contains_key("method")
        && (fields.contains_key("result") || fields.contains_key("error"));
    if is_response {
        return Ok(response(fields).unwrap_or(Message::Unusable));
    }
    if fields.get("jsonrpc").and_then(Value::as_str) != Some("2.0") {
        return Err(invalid("expected JSON-RPC version 2.0"));
    }
    let id = match fields.remove("id") {
        None => None,
        Some(id) => {
            Some(Id::deserialize(id).map_err(|_| invalid("an id must be an integer or a string"))?)
        }
    };
    let Some(Value::String(method)) = fields.remove("method") else {
        return Err(invalid("expected a method"));
    };
    let params = match fields.remove("params") {
        None => Value::Null,
        Some(params @ (Value::Object(_) | Value::Array(_))) => params,
        Some(_) => return Err(invalid("params must be an object or an array")),
    };
    Ok(match id {
        Some(id) => Message::Request { id, method, params },
        None => Message::Notification { method, params },
    })
}

fn response(mut fields: Map<String, Value>) -> Option<Message> {
    if fields.get("jsonrpc")? != "2.0" {
        return None;
    }
    let id = Id::deserialize(fields.remove("id")?).ok()?;
    let result = match (fields.remove("result"), fields.remove("error")) {
        (Some(result), None) => Ok(result),
        (None, Some(error)) => Err(error),
        _ => return None,
    };
    Some(Message::Response { id, result })
}

/// Writes messages to the client.
pub struct Output<W: Write> {
    output: W,
}

impl<W: Write> Output<W> {
    pub fn new(output: W) -> Self {
        Self { output }
    }

    /// A closed pipe is noticed by the reader, so write errors are dropped.
    fn write(&mut self, message: &Value) {
        let body = message.to_string();
        let _ = write!(self.output, "Content-Length: {}\r\n\r\n{body}", body.len());
        let _ = self.output.flush();
    }

    pub fn result(&mut self, id: &Id, result: Value) {
        self.write(&json!({ "jsonrpc": "2.0", "id": id, "result": result }));
    }

    pub fn error(&mut self, id: Option<&Id>, code: i32, message: &str, data: Option<Value>) {
        let mut error = json!({ "code": code, "message": message });
        if let Some(data) = data {
            error["data"] = data;
        }
        self.write(&json!({ "jsonrpc": "2.0", "id": id, "error": error }));
    }

    pub fn notify(&mut self, method: &str, params: Value) {
        self.write(&json!({ "jsonrpc": "2.0", "method": method, "params": params }));
    }

    pub fn request(&mut self, id: &str, method: &str, params: Option<Value>) {
        let mut message = json!({ "jsonrpc": "2.0", "id": id, "method": method });
        if let Some(params) = params {
            message["params"] = params;
        }
        self.write(&message);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn frames_are_read_until_the_input_ends() {
        let mut input: &[u8] =
            b"Content-Length: 2\r\nX-Other: 1\r\n\r\n{}Content-Length: 9\r\n\r\n{";
        assert_eq!(read_frame(&mut input).as_deref(), Some(b"{}".as_slice()));
        assert_eq!(read_frame(&mut input), None);
    }

    #[test]
    fn ids_and_params_are_validated() {
        let code = |body: &str| parse(body.as_bytes()).err().map(|error| error.code);
        assert_eq!(code(r#"{"jsonrpc":"2.0","id":1,"method":"a","params":[]}"#), None);
        assert_eq!(code(r#"{"jsonrpc":"2.0","id":null,"method":"a"}"#), Some(INVALID_REQUEST));
        assert_eq!(
            code(r#"{"jsonrpc":"2.0","id":2147483648,"method":"a"}"#),
            Some(INVALID_REQUEST)
        );
        assert_eq!(
            code(r#"{"jsonrpc":"2.0","id":1,"method":"a","params":3}"#),
            Some(INVALID_REQUEST)
        );
        assert_eq!(code(r#"{"jsonrpc":"2.0","id":1}"#), Some(INVALID_REQUEST));
        assert_eq!(code("{"), Some(PARSE_ERROR));
    }
}
