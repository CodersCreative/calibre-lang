use crate::{
    environment::MiddleEnvironment, scoping::ScopeId, symbols::VariableKey, tags::TagInfo,
};
use serde::{Deserialize, Serialize};
use std::path::PathBuf;
use ustr::Ustr;

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, Default)]
pub struct Testing {
    pub tests: Vec<Test>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub enum TestOrBench {
    Test,
    Bench,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Test {
    pub name: Ustr,
    pub function_name: VariableKey,
    pub kind: TestOrBench,
    pub skip: bool,
    pub skip_reason: Option<Ustr>,
    pub panics: bool,
    pub todo: bool,
    pub todo_reason: Option<Ustr>,
    pub scope_id: ScopeId,
    pub file_path: Option<PathBuf>,
    pub suites: Vec<Ustr>,
}

impl MiddleEnvironment {
    pub fn register_test(
        &mut self,
        name: Ustr,
        function_name: VariableKey,
        scope_id: ScopeId,
        file_path: Option<PathBuf>,
    ) {
        let (skip, skip_reason) = self
            .tagging
            .tag_info
            .iter()
            .find_map(|tag| match tag {
                TagInfo::Skip(reason) => Some((true, *reason)),
                _ => None,
            })
            .unwrap_or((false, None));

        let (todo, todo_reason) = self
            .tagging
            .tag_info
            .iter()
            .find_map(|tag| match tag {
                TagInfo::Todo(reason) => Some((true, *reason)),
                _ => None,
            })
            .unwrap_or((false, None));

        self.testing.tests.push(Test {
            name,
            function_name,
            suites: self
                .tagging
                .tag_info
                .iter()
                .filter_map(|tag| match tag {
                    TagInfo::Suite(x) => Some(*x),
                    _ => None,
                })
                .collect(),
            kind: if self.tagging.tag_info.contains(&TagInfo::Bench) {
                TestOrBench::Bench
            } else {
                TestOrBench::Test
            },
            panics: self.tagging.tag_info.contains(&TagInfo::Panics),
            skip,
            skip_reason,
            todo,
            todo_reason,
            scope_id,
            file_path,
        })
    }
}
