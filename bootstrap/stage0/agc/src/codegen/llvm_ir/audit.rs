//! Opt-in checks at the end of IR generation, before optimization or emission.

use std::collections::BTreeMap;

use inkwell::targets::TargetData;
use inkwell::types::{AnyType, BasicType, StructType};

use super::LlvmIrGenerator;
use crate::codegen::{CodegenError, CodegenResult};
use crate::diagnostics::messages as msg;
use crate::parser::ast;
use crate::types::{StructAttributes, Type, TypeContext, TypeLayout, field_offsets, struct_layout};

#[derive(Clone, Copy, PartialEq)]
enum Mode {
    Warn,
    Error,
    Count,
}

fn mode(key: &str) -> Option<Mode> {
    match std::env::var(key).as_deref() {
        Ok("warn") => Some(Mode::Warn),
        Ok("error") => Some(Mode::Error),
        Ok("count") if key == "SILVER_LATE_AUDIT" => Some(Mode::Count),
        _ => None,
    }
}

pub(crate) fn enabled() -> bool {
    mode("SILVER_LAYOUT_AUDIT").is_some() || mode("SILVER_LATE_AUDIT").is_some()
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Late {
    Method,
    Free,
    Drop,
}

pub(super) struct Audits {
    layout: Option<Mode>,
    late: Option<Mode>,
    instances: BTreeMap<(Late, String), usize>,
}

impl Audits {
    pub(super) fn from_env() -> Self {
        Self {
            layout: mode("SILVER_LAYOUT_AUDIT"),
            late: mode("SILVER_LATE_AUDIT"),
            instances: BTreeMap::new(),
        }
    }

    pub(super) fn record(&mut self, kind: Late, symbol: &str) {
        if self.late.is_some() {
            *self.instances.entry((kind, symbol.to_owned())).or_default() += 1;
        }
    }
}

#[derive(Default)]
struct LayoutReport {
    checked: usize,
    differences: Vec<String>,
}

impl LayoutReport {
    fn compare(&mut self, name: &str, part: &str, semantic: Option<usize>, llvm: Option<u64>) {
        if semantic.is_none() || semantic.map(|n| n as u64) != llvm {
            self.differences.push(msg::layout_difference(name, part, semantic, llvm));
        }
    }

    fn layout(&mut self, data: &TargetData, name: &str, layout: TypeLayout, ty: &dyn AnyType<'_>) {
        self.checked += 1;
        self.compare(name, "size", layout.size, Some(data.get_abi_size(ty)));
        self.compare(name, "alignment", layout.align, Some(data.get_abi_alignment(ty).into()));
    }
}

fn named(name: &str) -> Type {
    Type::Named { path: vec![name.into()], generics: Vec::new() }
}

impl<'ctx> LlvmIrGenerator<'ctx> {
    pub(super) fn finish_audits(&mut self) -> CodegenResult<()> {
        let mut failures = Vec::new();
        if let Some(mode) = self.audits.late {
            let mut counts = [0; 3];
            for ((kind, symbol), count) in &self.audits.instances {
                counts[*kind as usize] += count;
                eprintln!("late audit: {kind:?} {symbol} x{count}");
            }
            let total: usize = counts.iter().sum();
            let summary = msg::late_summary(total, counts);
            if mode == Mode::Error && total > 0 {
                failures.push(summary);
            } else {
                let prefix = if mode == Mode::Warn && total > 0 { "warning: " } else { "" };
                eprintln!("{prefix}{summary}");
            }
        }
        if let Some(mode) = self.audits.layout {
            let report = self.audit_layouts();
            let summary = msg::layout_summary(report.checked, report.differences.len());
            if mode == Mode::Error && !report.differences.is_empty() {
                failures.push(summary);
                failures.extend(report.differences);
            } else {
                eprintln!("{summary}");
                for difference in report.differences {
                    eprintln!("warning: {difference}");
                }
            }
        }
        if failures.is_empty() { Ok(()) } else { Err(CodegenError::new(failures.join("\n"))) }
    }

    // The checker indexes layouts by path. Give concrete instantiations
    // separate paths in the audit copy so Box<A> and Box<B> cannot collide.
    fn audit_type(&self, ty: &ast::Type) -> Type {
        Type::from_ast(ty).rewrite(&mut |ty| {
            let Type::Named { generics, .. } = ty else { return None };
            if generics.is_empty() {
                return None;
            }
            let key = ty.canonical_key();
            self.struct_fields.contains_key(&key).then(|| named(&key))
        })
    }

    fn audit_layouts(&mut self) -> LayoutReport {
        let data = self.target_data();
        let mut context = self.methods.type_context().clone();
        let mut report = LayoutReport::default();
        let mut structs = BTreeMap::new();
        for (key, fields) in &self.struct_fields {
            if self.struct_generics.contains_key(key)
                || self.union_types.contains(key)
                || fields.iter().any(|(_, ty)| self.has_generic_placeholder_type(ty))
            {
                continue;
            }
            let base = key.split('<').next().unwrap();
            let attrs = self.struct_attributes.get(base).cloned().unwrap_or_default();
            let types: Vec<_> = fields.iter().map(|(_, ty)| self.audit_type(ty)).collect();
            structs.insert(key.clone(), (types, attrs));
        }
        // Monomorphs and forward references can be missing from the checker.
        // Fill only missing entries, using semantic field types, never LLVM.
        let mut pending: Vec<_> = structs
            .iter()
            .filter(|(key, _)| context.layout_of(&named(key)).size.is_none())
            .collect();
        loop {
            let before = pending.len();
            pending.retain(|(key, (fields, attrs))| {
                let layout = struct_layout(&context, fields, attrs);
                if layout.size.is_none() {
                    return true;
                }
                context.register_named(std::slice::from_ref(key), layout);
                false
            });
            if pending.len() == before {
                break;
            }
        }
        for (key, (fields, attrs)) in structs {
            let Some(ty) = self.struct_types.get(&key).filter(|ty| ty.is_sized()) else {
                report.differences.push(msg::layout_unavailable(&key));
                continue;
            };
            report.layout(&data, &key, context.layout_of(&named(&key)), ty);
            let offsets = field_offsets(&context, &fields, &attrs);
            for (index, (name, _)) in self.struct_fields[&key].iter().enumerate() {
                let actual = data.offset_of_element(ty, index as u32);
                report.compare(
                    &key,
                    &format!("{name} offset"),
                    offsets.as_ref().map(|v| v[index]),
                    actual,
                );
            }
        }
        let enums: BTreeMap<_, _> = self.enum_backing_types.clone().into_iter().collect();
        for (key, backing) in enums {
            if self.struct_generics.contains_key(&key) {
                continue;
            }
            let mut expected = context.layout_of(&named(&key));
            if expected.size.is_none() {
                expected = context.layout_of(&Type::Primitive(backing.clone()));
            }
            if let Some(&ty) = self.enum_payload_layouts.get(&key) {
                let variants = &self.enum_variant_payload_types[&key];
                if variants.values().flatten().any(|ty| self.has_generic_placeholder_type(ty)) {
                    continue;
                }
                report.layout(&data, &key, expected, &ty);
                self.audit_payloads(&mut report, &context, &key, ty);
            } else if let Ok(ty) = self.lower_basic_type(&Type::Primitive(backing).to_ast()) {
                report.layout(&data, &key, expected, &ty);
            } else {
                report.differences.push(msg::layout_unavailable(&key));
            }
        }
        report
    }

    fn audit_payloads(
        &mut self,
        report: &mut LayoutReport,
        context: &TypeContext,
        key: &str,
        ty: StructType<'ctx>,
    ) {
        let variants: BTreeMap<_, _> =
            self.enum_variant_payload_types[key].clone().into_iter().collect();
        let attrs = StructAttributes::default();
        let fields =
            |types: &[ast::Type]| types.iter().map(|ty| self.audit_type(ty)).collect::<Vec<_>>();
        let layouts: Vec<_> = variants.values().map(|types| fields(types)).collect();
        let alignment = layouts.iter().try_fold(1, |max, types| {
            Some(usize::max(max, struct_layout(context, types, &attrs).align?))
        });
        // A two-byte tag precedes storage aligned for every variant.
        let start = alignment.map(|align| 2usize.next_multiple_of(align));
        let data = self.target_data();
        let actual = data.offset_of_element(&ty, 1);
        report.compare(key, "tag offset", Some(0), data.offset_of_element(&ty, 0));
        report.compare(key, "payload offset", start, actual);
        for ((variant, types), fields) in variants.iter().zip(layouts) {
            let offsets = field_offsets(context, &fields, &attrs);
            let llvm = self.enum_payload_field_offsets(types).ok();
            for index in 0..types.len() {
                report.compare(
                    key,
                    &format!("{variant}.{index} offset"),
                    start.zip(offsets.as_ref()).map(|(base, v)| base + v[index]),
                    actual.zip(llvm.as_ref()).map(|(base, v)| base + v[index]),
                );
            }
        }
    }
}
