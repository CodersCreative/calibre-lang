use super::*;
use crate::VM;
use calibre_lir::VariableKey;
use serde_json::{Value as JsonValue, json};

impl DebugSession {
    pub(super) fn service_request(&self, vm: &mut VM, request: DebugRequest) -> (bool, JsonValue) {
        match request {
            DebugRequest::StackTrace => (true, json!({ "stackFrames": self.stack_trace(vm) })),
            DebugRequest::Scopes { frame } => (
                true,
                json!({
                    "scopes": [{
                        "name": "Locals",
                        "variablesReference": frame,
                        "namedVariables": self.local_var_count(vm, frame),
                        "indexedVariables": 0,
                    }],
                }),
            ),
            DebugRequest::Variables { frame } => {
                (true, json!({ "variables": self.variables(vm, frame) }))
            }
            DebugRequest::Evaluate { expr } => (true, self.evaluate(vm, &expr)),
            DebugRequest::SetVariable { frame, name, value } => {
                self.set_variable(vm, frame, &name, &value)
            }
        }
    }

    fn set_variable(
        &self,
        vm: &mut VM,
        frame_idx: usize,
        name: &str,
        value: &str,
    ) -> (bool, JsonValue) {
        let parsed = match vm.evaluate_expr(value) {
            Ok(value) => value,
            Err(error) => {
                return (
                    false,
                    json!({"value": null, "message": format!("invalid value: {error}")}),
                );
            }
        };

        for (key, reg) in vm.frame_local_vars(frame_idx) {
            if key.name().as_str() == name || key.to_string() == name {
                let value = vm.get_reg_value_in_frame(frame_idx, reg).clone();
                let value = vm.resolve_value(value).unwrap_or_default();

                let ok = if value.is_ref_like() {
                    vm.write_alias_target(&value, parsed.clone()).is_some()
                } else {
                    vm.set_reg_value_in_frame(frame_idx, reg, parsed.clone())
                        .is_some()
                };

                if ok {
                    return (
                        true,
                        json!({"value": parsed.display(vm), "variablesReference": 0}),
                    );
                }
            }
        }

        let key = VariableKey::from(name);
        if vm.variables.contains_key(&key) {
            vm.variables.insert(key, parsed.clone());
            return (
                true,
                json!({"value": parsed.display(vm), "variablesReference": 0}),
            );
        }

        (
            false,
            json!({"value": null, "message": format!("unknown variable `{name}`")}),
        )
    }

    fn stack_trace(&self, vm: &VM) -> Vec<JsonValue> {
        vm.frames
            .iter()
            .enumerate()
            .rev()
            .filter(|(_, frame)| frame.func_name.is_some() || frame.debug_pos.is_some())
            .map(|(i, frame)| {
                let (offset, file) = frame.debug_pos.unwrap_or((0, None));

                let name = frame
                    .func_name
                    .as_ref()
                    .map(|n| n.to_string())
                    .unwrap_or_else(|| format!("<frame {}>", i));

                let mut frame = json!({
                    "id": i,
                    "name": name,
                    "column": 1,
                });

                frame["line"] = json!(self.line_of(file, offset).unwrap_or(1));

                if let Some(source) =
                    file.map(|f| json!({ "name": f.as_str(), "path": f.as_str() }))
                {
                    frame["source"] = source;
                }

                frame
            })
            .collect()
    }

    fn local_var_count(&self, vm: &VM, frame_idx: usize) -> usize {
        let mut count = vm.frame_local_vars(frame_idx).len();

        if vm
            .frames
            .get(frame_idx)
            .is_some_and(|frame| frame.func_name.is_none())
        {
            count += vm.variables.keys().count();
        }

        count
    }

    fn variables(&self, vm: &VM, frame_idx: usize) -> Vec<JsonValue> {
        let mut out: Vec<JsonValue> = vm
            .frame_local_vars(frame_idx)
            .iter()
            .map(|(name, reg)| {
                let value = vm.get_reg_value_in_frame(frame_idx, *reg).clone();

                let value = vm.resolve_value_shallow(&value).unwrap_or(value);

                json!({
                    "name": name.name().to_string(),
                    "value": value.display(vm),
                    "type": "variable",
                })
            })
            .collect();

        if vm
            .frames
            .get(frame_idx)
            .is_some_and(|frame| frame.func_name.is_none())
        {
            out.extend(vm.variables.keys().map(|name| {
                let value = vm
                    .variables
                    .get(name)
                    .map(|value| {
                        vm.resolve_value_shallow(value)
                            .unwrap_or_else(|_| value.clone())
                    })
                    .unwrap_or_default();

                json!({
                    "name": name.name().to_string(),
                    "value": value.display(vm),
                    "type": "variable",
                })
            }));
        }

        out.sort_by(|a, b| {
            a["name"]
                .as_str()
                .unwrap_or("")
                .cmp(b["name"].as_str().unwrap_or(""))
        });

        out
    }

    fn evaluate(&self, vm: &mut VM, expr: &str) -> JsonValue {
        let expr = expr.trim();

        if expr.is_empty() {
            return json!({"result": "", "variablesReference": 0});
        }

        match vm.evaluate_expr(expr) {
            Ok(value) => json!({
                "result": value.display(vm),
                "variablesReference": 0,
            }),
            Err(error) => json!({
                "result": format!("error: {error}"),
                "variablesReference": 0,
            }),
        }
    }
}
