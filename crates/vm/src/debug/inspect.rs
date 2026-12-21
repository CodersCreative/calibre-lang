use super::*;
use crate::VM;
use calibre_lir::VariableKey;
use serde_json::{Value as JsonValue, json};

impl DebugSession {
    pub(super) fn service_request(&self, vm: &mut VM, request: DebugRequest) -> (bool, JsonValue) {
        match request {
            DebugRequest::StackTrace => (true, json!(self.stack_trace(vm))),
            DebugRequest::Scopes { frame } => (
                true,
                json!([{
                    "name": "Locals",
                    "variablesReference": frame,
                    "namedVariables": vm
                        .frames
                        .get(frame)
                        .map(|f| f.var_map.len())
                        .unwrap_or(0),
                    "indexedVariables": 0,
                }]),
            ),
            DebugRequest::Variables { frame } => (true, json!(self.variables(vm, frame))),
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

        if let Some(frame) = vm.frames.get(frame_idx)
            && let Some((_, reg)) = frame
                .var_map
                .iter()
                .find(|(key, _)| key.name().as_str() == name || key.to_string() == name)
        {
            let reg = *reg;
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
            .map(|(i, frame)| {
                let (offset, file) = frame.debug_pos.unwrap_or((0, None));

                let name = frame
                    .func_name
                    .as_ref()
                    .map(|n| n.to_string())
                    .unwrap_or_else(|| format!("<frame {}>", i));

                json!({
                    "id": i,
                    "name": name,
                    "line": self.line_of(file, offset),
                    "column": 1,
                    "source": file.map(|f| json!({ "name": f.as_str(), "path": f.as_str() })),
                })
            })
            .collect()
    }

    fn variables(&self, vm: &VM, frame_idx: usize) -> Vec<JsonValue> {
        let Some(frame) = vm.frames.get(frame_idx) else {
            return Vec::new();
        };

        let mut out: Vec<JsonValue> = frame
            .var_map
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

        for i in (0..vm.frames.len()).rev() {
            let Some(frame) = vm.frames.get(i) else {
                continue;
            };

            if let Some((_, reg)) = frame
                .var_map
                .iter()
                .find(|(key, _)| key.name().as_str() == expr)
            {
                let value = vm.get_reg_value_in_frame(i, *reg).clone();
                let value = vm.resolve_value_shallow(&value).unwrap_or(value);

                return json!({
                    "result": value.display(vm),
                    "variablesReference": 0,
                });
            }
        }

        if let Some(value) = vm.variables.get(&VariableKey::from(expr)) {
            let value = vm
                .resolve_value_shallow(value)
                .unwrap_or_else(|_| value.clone());

            return json!({
                "result": value.display(vm),
                "variablesReference": 0,
            });
        }

        json!({
            "result": "null",
            "variablesReference": 0,
        })
    }
}
