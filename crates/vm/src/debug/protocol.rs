use serde_json::Value as JsonValue;
use ustr::Ustr;

#[derive(Debug, Clone)]
pub struct DebugLocation {
    pub function: Option<String>,
    pub file: Option<Ustr>,
    pub line: Option<usize>,
    pub offset: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StopReason {
    Entry,
    Breakpoint,
    Step,
    Pause,
    Exception,
}

#[derive(Debug)]
pub enum DebugEvent {
    Stopped {
        reason: StopReason,
        location: DebugLocation,
        message: Option<String>,
    },
    Continued,
    Terminated,
    Output(String),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum StepGranularity {
    #[default]
    Statement,
    Line,
    Instruction,
}

#[derive(Debug, Clone, Default)]
pub struct StepOptions {
    pub granularity: StepGranularity,
    pub target_id: Option<String>,
    pub skip_files: Vec<String>,
}

impl From<&JsonValue> for StepOptions {
    fn from(value: &JsonValue) -> Self {
        let granularity = match value.get("granularity").and_then(JsonValue::as_str) {
            Some("instruction") => StepGranularity::Instruction,
            Some("line") => StepGranularity::Line,
            _ => StepGranularity::Statement,
        };

        StepOptions {
            granularity,
            target_id: value
                .get("targetId")
                .and_then(JsonValue::as_str)
                .map(str::to_string),
            skip_files: value
                .get("skipFiles")
                .and_then(JsonValue::as_array)
                .map(|files| {
                    files
                        .iter()
                        .filter_map(|file| file.as_str().map(str::to_string))
                        .collect()
                })
                .unwrap_or_default(),
        }
    }
}
#[derive(Debug)]
pub enum DebugCommand {
    Continue,
    StepInto(StepOptions),
    StepOver(StepOptions),
    StepOut(StepOptions),
    Pause,
    Disconnect,
}

#[derive(Debug)]
pub enum DebugRequest {
    StackTrace,
    Scopes {
        frame: usize,
    },
    Variables {
        frame: usize,
    },
    Evaluate {
        expr: String,
    },
    SetVariable {
        frame: usize,
        name: String,
        value: String,
    },
}

#[derive(Debug)]
pub enum DebugInbound {
    Command(DebugCommand),
    Request { id: u64, request: DebugRequest },
}

#[derive(Debug)]
pub enum DebugOutbound {
    Event(DebugEvent),
    Response {
        id: u64,
        success: bool,
        result: JsonValue,
    },
}

#[derive(Debug, Clone)]
pub struct Breakpoint {
    pub offset: usize,
    pub condition: Option<String>,
    pub log_message: Option<String>,
}
