//! Self-contained IEEE-754 device math implementations for NVPTX kernels.
//!
//! Emits internal LLVM IR definitions (`__agk_math_*`) directly into the cloned
//! NVPTX module for pure `std.math` (`libm`) external declarations that survive
//! host dead-code elimination. Host CPU codegen is untouched, no CUDA SDK /
//! `libdevice.10.bc` is required, and unsupported functions remain rejected at
//! compile time rather than silently lowered to low-precision SFU approximations.

use inkwell::FloatPredicate;
use inkwell::IntPredicate;
use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::types::FunctionType;
use inkwell::values::{
    AsValueRef, BasicMetadataValueEnum, BasicValue, BasicValueEnum, FloatValue, FunctionValue,
    IntValue,
};
use llvm_sys::core::LLVMReplaceAllUsesWith;
use rustc_hash::FxHashMap as HashMap;

use crate::codegen::{CodegenError, CodegenResult};

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum MathSig {
    F32Unary,
    F64Unary,
    F32Binary,
    F64Binary,
    F32ToI64,
    F64ToI64,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum DeviceMathFn {
    Fmod,
    Fmodf,
    Remainder,
    Remainderf,
    // Rounding to i64
    Lrintf,
    Lroundf,
    Lrint,
    Lround,
    // f32 exponentials, logarithms, power
    Exp2f,
    Expf,
    Expm1f,
    Logf,
    Log2f,
    Log10f,
    Log1pf,
    Powf,
    // f64 exponentials, logarithms, power
    Exp2,
    Exp,
    Expm1,
    Log,
    Log2,
    Log10,
    Log1p,
    Pow,
    // f32 hyperbolic & inverse hyperbolic
    Tanhf,
    Sinhf,
    Coshf,
    Asinhf,
    Acoshf,
    Atanhf,
    // f64 hyperbolic & inverse hyperbolic
    Tanh,
    Sinh,
    Cosh,
    Asinh,
    Acosh,
    Atanh,
    // f32 & f64 power / norm
    Cbrtf,
    Hypotf,
    Cbrt,
    Hypot,
    // f32 & f64 inverse trigonometry
    Atanf,
    Atan2f,
    Asinf,
    Acosf,
    Atan,
    Atan2,
    Asin,
    Acos,
    // f32 full-range trigonometry (Cody-Waite + exact 192-bit Payne-Hanek)
    Sinf,
    Cosf,
    Tanf,
    // f64 full-range trigonometry (4-part Cody-Waite + exact 256-bit Payne-Hanek)
    Sin,
    Cos,
    Tan,
}

const DEVICE_MATH_TABLE: &[(&str, MathSig, DeviceMathFn)] = &[
    ("fmod", MathSig::F64Binary, DeviceMathFn::Fmod),
    ("fmodf", MathSig::F32Binary, DeviceMathFn::Fmodf),
    ("remainder", MathSig::F64Binary, DeviceMathFn::Remainder),
    ("remainderf", MathSig::F32Binary, DeviceMathFn::Remainderf),
    ("lrintf", MathSig::F32ToI64, DeviceMathFn::Lrintf),
    ("lroundf", MathSig::F32ToI64, DeviceMathFn::Lroundf),
    ("lrint", MathSig::F64ToI64, DeviceMathFn::Lrint),
    ("lround", MathSig::F64ToI64, DeviceMathFn::Lround),
    ("exp2f", MathSig::F32Unary, DeviceMathFn::Exp2f),
    ("expf", MathSig::F32Unary, DeviceMathFn::Expf),
    ("expm1f", MathSig::F32Unary, DeviceMathFn::Expm1f),
    ("logf", MathSig::F32Unary, DeviceMathFn::Logf),
    ("log2f", MathSig::F32Unary, DeviceMathFn::Log2f),
    ("log10f", MathSig::F32Unary, DeviceMathFn::Log10f),
    ("log1pf", MathSig::F32Unary, DeviceMathFn::Log1pf),
    ("powf", MathSig::F32Binary, DeviceMathFn::Powf),
    ("exp2", MathSig::F64Unary, DeviceMathFn::Exp2),
    ("exp", MathSig::F64Unary, DeviceMathFn::Exp),
    ("expm1", MathSig::F64Unary, DeviceMathFn::Expm1),
    ("log", MathSig::F64Unary, DeviceMathFn::Log),
    ("log2", MathSig::F64Unary, DeviceMathFn::Log2),
    ("log10", MathSig::F64Unary, DeviceMathFn::Log10),
    ("log1p", MathSig::F64Unary, DeviceMathFn::Log1p),
    ("pow", MathSig::F64Binary, DeviceMathFn::Pow),
    ("tanhf", MathSig::F32Unary, DeviceMathFn::Tanhf),
    ("sinhf", MathSig::F32Unary, DeviceMathFn::Sinhf),
    ("coshf", MathSig::F32Unary, DeviceMathFn::Coshf),
    ("asinhf", MathSig::F32Unary, DeviceMathFn::Asinhf),
    ("acoshf", MathSig::F32Unary, DeviceMathFn::Acoshf),
    ("atanhf", MathSig::F32Unary, DeviceMathFn::Atanhf),
    ("tanh", MathSig::F64Unary, DeviceMathFn::Tanh),
    ("sinh", MathSig::F64Unary, DeviceMathFn::Sinh),
    ("cosh", MathSig::F64Unary, DeviceMathFn::Cosh),
    ("asinh", MathSig::F64Unary, DeviceMathFn::Asinh),
    ("acosh", MathSig::F64Unary, DeviceMathFn::Acosh),
    ("atanh", MathSig::F64Unary, DeviceMathFn::Atanh),
    ("cbrtf", MathSig::F32Unary, DeviceMathFn::Cbrtf),
    ("hypotf", MathSig::F32Binary, DeviceMathFn::Hypotf),
    ("cbrt", MathSig::F64Unary, DeviceMathFn::Cbrt),
    ("hypot", MathSig::F64Binary, DeviceMathFn::Hypot),
    ("atanf", MathSig::F32Unary, DeviceMathFn::Atanf),
    ("atan2f", MathSig::F32Binary, DeviceMathFn::Atan2f),
    ("asinf", MathSig::F32Unary, DeviceMathFn::Asinf),
    ("acosf", MathSig::F32Unary, DeviceMathFn::Acosf),
    ("atan", MathSig::F64Unary, DeviceMathFn::Atan),
    ("atan2", MathSig::F64Binary, DeviceMathFn::Atan2),
    ("asin", MathSig::F64Unary, DeviceMathFn::Asin),
    ("acos", MathSig::F64Unary, DeviceMathFn::Acos),
    ("sinf", MathSig::F32Unary, DeviceMathFn::Sinf),
    ("cosf", MathSig::F32Unary, DeviceMathFn::Cosf),
    ("tanf", MathSig::F32Unary, DeviceMathFn::Tanf),
    ("sin", MathSig::F64Unary, DeviceMathFn::Sin),
    ("cos", MathSig::F64Unary, DeviceMathFn::Cos),
    ("tan", MathSig::F64Unary, DeviceMathFn::Tan),
];

/// Replaces every surviving external `libm` declaration in `nv_mod` that has a
/// verified device implementation, deleting the replaced external declaration.
pub(super) fn rewrite_device_math_calls<'nv>(
    ctx: &'nv Context,
    nv_mod: &Module<'nv>,
) -> CodegenResult<()> {
    let mut emitter = Emitter::new(ctx, nv_mod);
    for &(sym, sig, kind) in DEVICE_MATH_TABLE {
        let Some(old_fn) = nv_mod.get_function(sym) else {
            continue;
        };
        if old_fn.count_basic_blocks() > 0 || old_fn.get_linkage() != Linkage::External {
            continue;
        }
        let expected_ty = sig_fn_type(ctx, sig);
        let old_ty = old_fn.get_type();
        if old_ty.is_var_arg() || old_ty != expected_ty {
            continue;
        }
        let impl_fn = emitter.get_or_emit(kind)?;
        unsafe {
            LLVMReplaceAllUsesWith(old_fn.as_value_ref(), impl_fn.as_value_ref());
            old_fn.delete();
        }
    }
    Ok(())
}

fn sig_fn_type<'nv>(ctx: &'nv Context, sig: MathSig) -> FunctionType<'nv> {
    let f32_ty = ctx.f32_type();
    let f64_ty = ctx.f64_type();
    let i64_ty = ctx.i64_type();
    match sig {
        MathSig::F32Unary => f32_ty.fn_type(&[f32_ty.into()], false),
        MathSig::F64Unary => f64_ty.fn_type(&[f64_ty.into()], false),
        MathSig::F32Binary => f32_ty.fn_type(&[f32_ty.into(), f32_ty.into()], false),
        MathSig::F64Binary => f64_ty.fn_type(&[f64_ty.into(), f64_ty.into()], false),
        MathSig::F32ToI64 => i64_ty.fn_type(&[f32_ty.into()], false),
        MathSig::F64ToI64 => i64_ty.fn_type(&[f64_ty.into()], false),
    }
}

struct Emitter<'nv, 'm> {
    ctx: &'nv Context,
    module: &'m Module<'nv>,
    cache: HashMap<DeviceMathFn, FunctionValue<'nv>>,
    trig_reduce_f32: Option<FunctionValue<'nv>>,
    trig_reduce_f64: Option<FunctionValue<'nv>>,
    asin_small_f32: Option<FunctionValue<'nv>>,
    asin_small_f64: Option<FunctionValue<'nv>>,
}

impl<'nv, 'm> Emitter<'nv, 'm> {
    fn new(ctx: &'nv Context, module: &'m Module<'nv>) -> Self {
        Self {
            ctx,
            module,
            cache: HashMap::default(),
            trig_reduce_f32: None,
            trig_reduce_f64: None,
            asin_small_f32: None,
            asin_small_f64: None,
        }
    }

    fn unique_name(&self, base: &str) -> String {
        if self.module.get_function(base).is_none() {
            return base.to_string();
        }
        let mut n = 1usize;
        loop {
            let cand = format!("{base}_{n}");
            if self.module.get_function(&cand).is_none() {
                return cand;
            }
            n += 1;
        }
    }

    fn unique_global_name(&self, base: &str) -> String {
        if self.module.get_global(base).is_none() {
            return base.to_string();
        }
        let mut n = 1usize;
        loop {
            let cand = format!("{base}_{n}");
            if self.module.get_global(&cand).is_none() {
                return cand;
            }
            n += 1;
        }
    }

    fn add_internal_fn(&self, base: &str, ty: FunctionType<'nv>) -> FunctionValue<'nv> {
        let name = self.unique_name(base);
        let f = self.module.add_function(&name, ty, Some(Linkage::Internal));
        for attr_name in ["nounwind", "willreturn"] {
            let kind = Attribute::get_named_enum_kind_id(attr_name);
            if kind != 0 {
                f.add_attribute(
                    AttributeLoc::Function,
                    self.ctx.create_enum_attribute(kind, 0),
                );
            }
        }
        f
    }

    fn ir(&self) -> Ir<'nv, 'm> {
        Ir {
            ctx: self.ctx,
            module: self.module,
            b: self.ctx.create_builder(),
        }
    }

    fn get_or_emit(&mut self, kind: DeviceMathFn) -> CodegenResult<FunctionValue<'nv>> {
        if let Some(&f) = self.cache.get(&kind) {
            return Ok(f);
        }
        let f = match kind {
            DeviceMathFn::Fmod => self.emit_remainder("fmod", MathSig::F64Binary, false)?,
            DeviceMathFn::Fmodf => self.emit_remainder("fmodf", MathSig::F32Binary, false)?,
            DeviceMathFn::Remainder => {
                self.emit_remainder("remainder", MathSig::F64Binary, true)?
            }
            DeviceMathFn::Remainderf => {
                self.emit_remainder("remainderf", MathSig::F32Binary, true)?
            }
            DeviceMathFn::Lrintf => self.emit_to_i64_f32("lrintf", "llvm.rint.f32")?,
            DeviceMathFn::Lroundf => self.emit_to_i64_f32("lroundf", "llvm.round.f32")?,
            DeviceMathFn::Lrint => self.emit_to_i64_f64("lrint", "llvm.rint.f64")?,
            DeviceMathFn::Lround => self.emit_to_i64_f64("lround", "llvm.round.f64")?,
            DeviceMathFn::Exp2f => self.emit_exp2f()?,
            DeviceMathFn::Expf => self.emit_expf()?,
            DeviceMathFn::Expm1f => self.emit_expm1f()?,
            DeviceMathFn::Logf => self.emit_log_family_f32(LogBase::E)?,
            DeviceMathFn::Log2f => self.emit_log_family_f32(LogBase::Two)?,
            DeviceMathFn::Log10f => self.emit_log_family_f32(LogBase::Ten)?,
            DeviceMathFn::Log1pf => self.emit_log1pf()?,
            DeviceMathFn::Powf => self.emit_powf()?,
            DeviceMathFn::Exp2 => self.emit_exp2()?,
            DeviceMathFn::Exp => self.emit_exp()?,
            DeviceMathFn::Expm1 => self.emit_expm1()?,
            DeviceMathFn::Log => self.emit_log_family_f64(LogBase::E)?,
            DeviceMathFn::Log2 => self.emit_log_family_f64(LogBase::Two)?,
            DeviceMathFn::Log10 => self.emit_log_family_f64(LogBase::Ten)?,
            DeviceMathFn::Log1p => self.emit_log1p()?,
            DeviceMathFn::Pow => self.emit_pow()?,
            DeviceMathFn::Tanhf => self.emit_tanhf()?,
            DeviceMathFn::Sinhf => self.emit_sinhf()?,
            DeviceMathFn::Coshf => self.emit_coshf()?,
            DeviceMathFn::Asinhf => self.emit_asinhf()?,
            DeviceMathFn::Acoshf => self.emit_acoshf()?,
            DeviceMathFn::Atanhf => self.emit_atanhf()?,
            DeviceMathFn::Tanh => self.emit_tanh()?,
            DeviceMathFn::Sinh => self.emit_sinh()?,
            DeviceMathFn::Cosh => self.emit_cosh()?,
            DeviceMathFn::Asinh => self.emit_asinh()?,
            DeviceMathFn::Acosh => self.emit_acosh()?,
            DeviceMathFn::Atanh => self.emit_atanh()?,
            DeviceMathFn::Cbrtf => self.emit_cbrtf()?,
            DeviceMathFn::Hypotf => self.emit_hypotf()?,
            DeviceMathFn::Cbrt => self.emit_cbrt()?,
            DeviceMathFn::Hypot => self.emit_hypot()?,
            DeviceMathFn::Atanf => self.emit_atanf()?,
            DeviceMathFn::Atan2f => self.emit_atan2f()?,
            DeviceMathFn::Asinf => self.emit_asinf()?,
            DeviceMathFn::Acosf => self.emit_acosf()?,
            DeviceMathFn::Atan => self.emit_atan()?,
            DeviceMathFn::Atan2 => self.emit_atan2()?,
            DeviceMathFn::Asin => self.emit_asin()?,
            DeviceMathFn::Acos => self.emit_acos()?,
            DeviceMathFn::Sinf => self.emit_sincosf(false)?,
            DeviceMathFn::Cosf => self.emit_sincosf(true)?,
            DeviceMathFn::Tanf => self.emit_tanf()?,
            DeviceMathFn::Sin => self.emit_sincos(false)?,
            DeviceMathFn::Cos => self.emit_sincos(true)?,
            DeviceMathFn::Tan => self.emit_tan()?,
        };
        self.cache.insert(kind, f);
        Ok(f)
    }

    // Binary long division avoids forming x/y, which may overflow or lose
    // the low quotient bits. Every accepted subtraction has operands within
    // a factor of two and is therefore exact, even for subnormal divisors.
    fn emit_remainder(
        &self,
        tag: &str,
        sig: MathSig,
        nearest: bool,
    ) -> CodegenResult<FunctionValue<'nv>> {
        use FloatPredicate::{OEQ, OGE, OGT, OLE, OLT};
        let f = self.add_internal_fn(&format!("__agk_math_{tag}"), sig_fn_type(self.ctx, sig));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let invalid = self.ctx.append_basic_block(f, "invalid");
        let scale = self.ctx.append_basic_block(f, "scale");
        let divide = self.ctx.append_basic_block(f, "divide");
        let finish = self.ctx.append_basic_block(f, "finish");
        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let y = f.get_nth_param(1).unwrap().into_float_value();
        let ty = x.get_type();
        let one = ty.const_float(1.0);
        let (ax, ay, sign) = if sig == MathSig::F32Binary {
            (ir.fabs_f32(x)?, ir.fabs_f32(y)?, ir.copysign_f32(one, x)?)
        } else {
            (ir.fabs_f64(x)?, ir.fabs_f64(y)?, ir.copysign_f64(one, x)?)
        };
        let finite = ir.fcmp(OLT, ax, ty.const_float(f64::INFINITY))?;
        let nonzero = ir.fcmp(OGT, ay, ty.const_zero())?;
        ir.br_cond(ir.and(finite, nonzero)?, scale, invalid)?;
        ir.pos(invalid);
        ir.ret(ty.const_float(f64::NAN))?;

        ir.pos(scale);
        let factor = ir.b.build_phi(ty, "factor").map_err(ir_err)?;
        let largest = factor.as_basic_value().into_float_value();
        let doubled = ir.fadd(largest, largest)?;
        factor.add_incoming(&[(&ay, entry), (&doubled, scale)]);
        ir.br_cond(ir.fcmp(OLE, doubled, ax)?, scale, divide)?;

        ir.pos(divide);
        let divisor = ir.b.build_phi(ty, "divisor").map_err(ir_err)?;
        let residual = ir.b.build_phi(ty, "residual").map_err(ir_err)?;
        let d = divisor.as_basic_value().into_float_value();
        let r = residual.as_basic_value().into_float_value();
        let take = ir.fcmp(OGE, r, d)?;
        let rem = ir.sel_f(take, ir.fsub(r, d)?, r)?;
        let half = ir.fmul(d, ty.const_float(0.5))?;
        divisor.add_incoming(&[(&largest, scale), (&half, divide)]);
        residual.add_incoming(&[(&ax, scale), (&rem, divide)]);
        ir.br_cond(ir.fcmp(OEQ, d, ay)?, finish, divide)?;

        ir.pos(finish);
        let result = if nearest {
            // The final quotient bit breaks halfway ties towards even.
            // Comparing distances avoids underflow in ay/2.
            let gap = ir.fsub(ay, rem)?;
            let tie_up = ir.and(ir.fcmp(OEQ, rem, gap)?, take)?;
            let up = ir.or(ir.fcmp(OGT, rem, gap)?, tie_up)?;
            ir.sel_f(up, ir.fneg(gap)?, rem)?
        } else {
            rem
        };
        ir.ret(ir.fmul(sign, result)?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // Rounding to i64
    // -------------------------------------------------------------------------

    fn emit_to_i64_f32(&self, tag: &str, intr: &str) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn(
            &format!("__agk_math_{tag}"),
            sig_fn_type(self.ctx, MathSig::F32ToI64),
        );
        let ir = self.ir();
        ir.pos(self.ctx.append_basic_block(f, "entry"));
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let rounded = ir.call_f32_1(intr, x)?;
        let out = ir.fptosi_i64(rounded)?;
        ir.ret(out)?;
        Ok(f)
    }

    fn emit_to_i64_f64(&self, tag: &str, intr: &str) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn(
            &format!("__agk_math_{tag}"),
            sig_fn_type(self.ctx, MathSig::F64ToI64),
        );
        let ir = self.ir();
        ir.pos(self.ctx.append_basic_block(f, "entry"));
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let rounded = ir.call_f64_1(intr, x)?;
        let out = ir.fptosi_i64(rounded)?;
        ir.ret(out)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // f32 exponentials: exp2f, expf, expm1f
    // -------------------------------------------------------------------------

    fn emit_exp2f(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_exp2f", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_norm = self.ctx.append_basic_block(f, "norm");
        let bb_spec = self.ctx.append_basic_block(f, "spec");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let in_hi = ir.fcmp(FloatPredicate::OLT, x, ir.f32(128.0))?;
        let in_lo = ir.fcmp(FloatPredicate::OGT, x, ir.f32(-150.0))?;
        let in_range = ir.and(in_hi, in_lo)?;
        ir.br_cond(in_range, bb_norm, bb_spec)?;

        ir.pos(bb_spec);
        let is_nan = ir.is_nan(x)?;
        let nan_val = ir.fadd(x, x)?;
        let is_ov = ir.fcmp(FloatPredicate::OGE, x, ir.f32(128.0))?;
        let ov_or_zero = ir.sel_f(is_ov, ir.f32_bits(0x7f800000), ir.f32(0.0))?;
        let spec_res = ir.sel_f(is_nan, nan_val, ov_or_zero)?;
        ir.ret(spec_res)?;

        ir.pos(bb_norm);
        let k = ir.rint_f32(x)?;
        let r = ir.fsub(x, k)?;
        let ki = ir.fptosi_i32(k)?;
        let p = emit_exp2_poly_f32(&ir, r)?;
        let res = ir.ldexp_f32(p, ki)?;
        ir.ret(res)?;
        Ok(f)
    }

    fn emit_expf(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_expf", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_norm = self.ctx.append_basic_block(f, "norm");
        let bb_spec = self.ctx.append_basic_block(f, "spec");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        // 0x42b17218 = 88.72283935546875 (smallest f32 where e^x > FLT_MAX).
        let hi_lim = ir.f32_bits(0x42b17218);
        let lo_lim = ir.f32(-104.0);
        let in_hi = ir.fcmp(FloatPredicate::OLT, x, hi_lim)?;
        let in_lo = ir.fcmp(FloatPredicate::OGT, x, lo_lim)?;
        let in_range = ir.and(in_hi, in_lo)?;
        ir.br_cond(in_range, bb_norm, bb_spec)?;

        ir.pos(bb_spec);
        let is_nan = ir.is_nan(x)?;
        let nan_val = ir.fadd(x, x)?;
        let is_ov = ir.fcmp(FloatPredicate::OGE, x, hi_lim)?;
        let ov_or_zero = ir.sel_f(is_ov, ir.f32_bits(0x7f800000), ir.f32(0.0))?;
        let spec_res = ir.sel_f(is_nan, nan_val, ov_or_zero)?;
        ir.ret(spec_res)?;

        ir.pos(bb_norm);
        let k = ir.rint_f32(ir.fmul(x, ir.f32_bits(0x3fb8aa3b))?)?;
        let nk = ir.fneg(k)?;
        let r1 = ir.fma_f32(nk, ir.f32_bits(0x3f317218), x)?;
        let r = ir.fma_f32(nk, ir.f32_bits(0xb102e308), r1)?;
        let ki = ir.fptosi_i32(k)?;
        let q = emit_expm1_poly_f32(&ir, r)?;
        let p = ir.fadd(ir.f32(1.0), q)?;
        let res = ir.ldexp_f32(p, ki)?;
        ir.ret(res)?;
        Ok(f)
    }

    fn emit_expm1f(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn(
            "__agk_math_expm1f",
            sig_fn_type(self.ctx, MathSig::F32Unary),
        );
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_small = self.ctx.append_basic_block(f, "small");
        let bb_gen = self.ctx.append_basic_block(f, "gen");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let hi_lim = ir.f32_bits(0x42b17218);
        let lo_lim = ir.f32(-18.0);
        let in_hi = ir.fcmp(FloatPredicate::OLT, x, hi_lim)?;
        let in_lo = ir.fcmp(FloatPredicate::OGT, x, lo_lim)?;
        let in_range = ir.and(in_hi, in_lo)?;
        let bb_check_small = self.ctx.append_basic_block(f, "check_small");
        ir.br_cond(in_range, bb_check_small, bb_spec)?;

        ir.pos(bb_spec);
        let is_nan = ir.is_nan(x)?;
        let nan_val = ir.fadd(x, x)?;
        let is_ov = ir.fcmp(FloatPredicate::OGE, x, hi_lim)?;
        let ov_or_m1 = ir.sel_f(is_ov, ir.f32_bits(0x7f800000), ir.f32(-1.0))?;
        ir.ret(ir.sel_f(is_nan, nan_val, ov_or_m1)?)?;

        ir.pos(bb_check_small);
        let ax = ir.fabs_f32(x)?;
        let is_small = ir.fcmp(FloatPredicate::OLE, ax, ir.f32(0.34657359))?;
        ir.br_cond(is_small, bb_small, bb_gen)?;

        ir.pos(bb_small);
        // Preserves -0.0 and avoids cancellation near 0.
        let is_zero = ir.fcmp(FloatPredicate::OEQ, x, ir.f32(0.0))?;
        let q = emit_expm1_poly_f32(&ir, x)?;
        ir.ret(ir.sel_f(is_zero, x, q)?)?;

        ir.pos(bb_gen);
        let k = ir.rint_f32(ir.fmul(x, ir.f32_bits(0x3fb8aa3b))?)?;
        let nk = ir.fneg(k)?;
        let r1 = ir.fma_f32(nk, ir.f32_bits(0x3f317218), x)?;
        let r = ir.fma_f32(nk, ir.f32_bits(0xb102e308), r1)?;
        let ki = ir.fptosi_i32(k)?;
        let q = emit_expm1_poly_f32(&ir, r)?;
        // For ki >= 25, 2^k - 1 rounds to 2^k in f32; for -25 <= ki <= 24,
        // t = 2^ki and (t - 1.0) are exact, so fma(q, t, t - 1.0) is <= 1 ULP.
        let is_big = ir.icmp(IntPredicate::SGE, ki, ir.i32(25))?;
        let big_res = ir.ldexp_f32(ir.fadd(ir.f32(1.0), q)?, ki)?;
        let t = ir.ldexp_f32(ir.f32(1.0), ki)?;
        let t_m1 = ir.fsub(t, ir.f32(1.0))?;
        let mid_res = ir.fma_f32(q, t, t_m1)?;
        ir.ret(ir.sel_f(is_big, big_res, mid_res)?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // f32 logarithms: logf, log2f, log10f, log1pf
    // -------------------------------------------------------------------------

    fn emit_log_family_f32(&self, base: LogBase) -> CodegenResult<FunctionValue<'nv>> {
        let name = match base {
            LogBase::E => "__agk_math_logf",
            LogBase::Two => "__agk_math_log2f",
            LogBase::Ten => "__agk_math_log10f",
        };
        let f = self.add_internal_fn(name, sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_norm = self.ctx.append_basic_block(f, "norm");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let gt_zero = ir.fcmp(FloatPredicate::OGT, x, ir.f32(0.0))?;
        let lt_inf = ir.fcmp(FloatPredicate::OLT, x, ir.f32_bits(0x7f800000))?;
        let finite_pos = ir.and(gt_zero, lt_inf)?;
        ir.br_cond(finite_pos, bb_norm, bb_spec)?;

        ir.pos(bb_spec);
        let is_zero = ir.fcmp(FloatPredicate::OEQ, x, ir.f32(0.0))?;
        let is_pinf = ir.fcmp(FloatPredicate::OEQ, x, ir.f32_bits(0x7f800000))?;
        let is_nan = ir.is_nan(x)?;
        let qnan = ir.f32_bits(0x7fc00000);
        let r0 = ir.sel_f(is_nan, ir.fadd(x, x)?, qnan)?;
        let r1 = ir.sel_f(is_pinf, x, r0)?;
        let r2 = ir.sel_f(is_zero, ir.f32_bits(0xff800000), r1)?;
        ir.ret(r2)?;

        ir.pos(bb_norm);
        let (e_f, mh, ml) = emit_log_decomp_f32(&ir, x)?;
        let res = match base {
            LogBase::E => {
                // LN2 = 0x3f317200 + 0x35bfbe8e (bottom 8 bits of HI zeroed -> e_f * HI exact).
                let lo = ir.fma_f32(e_f, ir.f32_bits(0x35bfbe8e), ir.fadd(mh, ml)?)?;
                ir.fma_f32(e_f, ir.f32_bits(0x3f317200), lo)?
            }
            LogBase::Two => {
                let (lhi, llo) = emit_log2_combine_f32(&ir, e_f, mh, ml)?;
                ir.fadd(lhi, llo)?
            }
            LogBase::Ten => {
                // LOG10(m) = (mh + ml) * (LOG10E_HI + LOG10E_LO)
                let qhi = ir.fmul(mh, ir.f32_bits(0x3ede5bd9))?;
                let qerr = ir.fma_f32(mh, ir.f32_bits(0x3ede5bd9), ir.fneg(qhi)?)?;
                let qlo = ir.fadd(
                    qerr,
                    ir.fma_f32(
                        mh,
                        ir.f32_bits(0xb22d91af),
                        ir.fmul(ml, ir.f32_bits(0x3ede5bd9))?,
                    )?,
                )?;
                // LOG10(2) = 0x3e9a2000 + 0x369a84fc (bottom 8 bits of HI zeroed).
                let e_hi = ir.fmul(e_f, ir.f32_bits(0x3e9a2000))?;
                let e_lo = ir.fmul(e_f, ir.f32_bits(0x369a84fc))?;
                let (shi, slo) = two_sum_f32(&ir, e_hi, qhi)?;
                ir.fadd(shi, ir.fadd(slo, ir.fadd(e_lo, qlo)?)?)?
            }
        };
        ir.ret(res)?;
        Ok(f)
    }

    fn emit_log1pf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let logf_fn = self.get_or_emit(DeviceMathFn::Logf)?;
        let f = self.add_internal_fn(
            "__agk_math_log1pf",
            sig_fn_type(self.ctx, MathSig::F32Unary),
        );
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_small = self.ctx.append_basic_block(f, "small");
        let bb_gen = self.ctx.append_basic_block(f, "gen");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let gt_m1 = ir.fcmp(FloatPredicate::OGT, x, ir.f32(-1.0))?;
        let lt_inf = ir.fcmp(FloatPredicate::OLT, x, ir.f32_bits(0x7f800000))?;
        let ok = ir.and(gt_m1, lt_inf)?;
        let bb_chk = self.ctx.append_basic_block(f, "chk");
        ir.br_cond(ok, bb_chk, bb_spec)?;

        ir.pos(bb_spec);
        let is_m1 = ir.fcmp(FloatPredicate::OEQ, x, ir.f32(-1.0))?;
        let is_pinf = ir.fcmp(FloatPredicate::OEQ, x, ir.f32_bits(0x7f800000))?;
        let is_nan = ir.is_nan(x)?;
        let r0 = ir.sel_f(is_nan, ir.fadd(x, x)?, ir.f32_bits(0x7fc00000))?;
        let r1 = ir.sel_f(is_pinf, x, r0)?;
        let r2 = ir.sel_f(is_m1, ir.f32_bits(0xff800000), r1)?;
        ir.ret(r2)?;

        ir.pos(bb_chk);
        let ge_lo = ir.fcmp(FloatPredicate::OGE, x, ir.f32(-0.29289323))?;
        let le_hi = ir.fcmp(FloatPredicate::OLE, x, ir.f32(0.41421342))?;
        ir.br_cond(ir.and(ge_lo, le_hi)?, bb_small, bb_gen)?;

        ir.pos(bb_small);
        // Preserves -0.0 when x == -0.0.
        let is_zero = ir.fcmp(FloatPredicate::OEQ, x, ir.f32(0.0))?;
        let (mh, ml) = emit_ln1p_hilo(&ir, x)?;
        let sum = ir.fadd(mh, ml)?;
        ir.ret(ir.sel_f(is_zero, x, sum)?)?;

        ir.pos(bb_gen);
        let u = ir.fadd(ir.f32(1.0), x)?;
        let lu = ir.call_fn_f(logf_fn, &[u.into()])?;
        // Compensate rounding lost in `u = 1.0 + x` via TwoSum.
        let is_big = ir.fcmp(FloatPredicate::OGE, x, ir.f32(16777216.0))?;
        let ge_one = ir.fcmp(FloatPredicate::OGE, x, ir.f32(1.0))?;
        let c_hi = ir.fadd(ir.fsub(x, u)?, ir.f32(1.0))?;
        let c_lo = ir.fadd(ir.fsub(ir.f32(1.0), u)?, x)?;
        let c = ir.sel_f(ge_one, c_hi, c_lo)?;
        let corr = ir.fdiv(c, u)?;
        let adj = ir.fadd(lu, corr)?;
        ir.ret(ir.sel_f(is_big, lu, adj)?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // f32 power: powf(x, y) (pure FP32 double-float, full IEEE-754 special cases)
    // -------------------------------------------------------------------------

    fn emit_powf(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_powf", sig_fn_type(self.ctx, MathSig::F32Binary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_not_trivial = self.ctx.append_basic_block(f, "not_trivial");
        let bb_non_nan = self.ctx.append_basic_block(f, "non_nan");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_core = self.ctx.append_basic_block(f, "core");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let y = f.get_nth_param(1).unwrap().into_float_value();
        let one = ir.f32(1.0);
        let zero = ir.f32(0.0);
        let inf = ir.f32_bits(0x7f800000);
        let qnan = ir.f32_bits(0x7fc00000);

        // IEEE-754: pow(1.0, y) == 1.0 and pow(x, +-0.0) == 1.0 even for NaN/Inf.
        let x_is_one = ir.fcmp(FloatPredicate::OEQ, x, one)?;
        let y_is_zero = ir.fcmp(FloatPredicate::OEQ, y, zero)?;
        let bb_ret_one = self.ctx.append_basic_block(f, "ret_one");
        ir.br_cond(ir.or(x_is_one, y_is_zero)?, bb_ret_one, bb_not_trivial)?;
        ir.pos(bb_ret_one);
        ir.ret(one)?;

        ir.pos(bb_not_trivial);
        let any_nan = ir.fcmp(FloatPredicate::UNO, x, y)?;
        let bb_ret_nan = self.ctx.append_basic_block(f, "ret_nan");
        ir.br_cond(any_nan, bb_ret_nan, bb_non_nan)?;
        ir.pos(bb_ret_nan);
        ir.ret(ir.fadd(x, y)?)?;

        ir.pos(bb_non_nan);
        let ax = ir.fabs_f32(x)?;
        let ay = ir.fabs_f32(y)?;
        let x_is_zero = ir.fcmp(FloatPredicate::OEQ, ax, zero)?;
        let x_is_inf = ir.fcmp(FloatPredicate::OEQ, ax, inf)?;
        let y_is_inf = ir.fcmp(FloatPredicate::OEQ, ay, inf)?;
        let is_spec = ir.or(ir.or(x_is_zero, x_is_inf)?, y_is_inf)?;
        ir.br_cond(is_spec, bb_spec, bb_core)?;

        // Special-case block: x == +-0, x == +-Inf, or y == +-Inf (neither NaN).
        ir.pos(bb_spec);
        let y_lt_zero = ir.fcmp(FloatPredicate::OLT, y, zero)?;
        let y_finite = ir.fcmp(FloatPredicate::OLT, ay, inf)?;
        let y_trunc = ir.trunc_f32(y)?;
        let y_is_int = ir.and(y_finite, ir.fcmp(FloatPredicate::OEQ, y_trunc, y)?)?;
        let y_half = ir.fmul(y, ir.f32(0.5))?;
        let y_half_t2 = ir.fmul(ir.trunc_f32(y_half)?, ir.f32(2.0))?;
        let y_is_odd = ir.and(y_is_int, ir.fcmp(FloatPredicate::ONE, y_half_t2, y)?)?;

        // x == +-0
        let z_neg_y = ir.sel_f(y_is_odd, ir.copysign_f32(inf, x)?, inf)?;
        let z_pos_y = ir.sel_f(y_is_odd, ir.copysign_f32(zero, x)?, zero)?;
        let res_x_zero = ir.sel_f(y_lt_zero, z_neg_y, z_pos_y)?;

        // y == +-Inf
        let ax_eq_1 = ir.fcmp(FloatPredicate::OEQ, ax, one)?;
        let ax_lt_1 = ir.fcmp(FloatPredicate::OLT, ax, one)?;
        let y_pinf_res = ir.sel_f(ax_lt_1, zero, inf)?;
        let y_ninf_res = ir.sel_f(ax_lt_1, inf, zero)?;
        let res_y_inf_non1 = ir.sel_f(y_lt_zero, y_ninf_res, y_pinf_res)?;
        let res_y_inf = ir.sel_f(ax_eq_1, one, res_y_inf_non1)?;

        // x == +-Inf (and y finite non-zero)
        let x_is_neg = ir.fcmp(FloatPredicate::OLT, x, zero)?;
        let neg_odd = ir.and(x_is_neg, y_is_odd)?;
        let inf_neg_y = ir.sel_f(neg_odd, ir.f32(-0.0), zero)?;
        let inf_pos_y = ir.sel_f(neg_odd, ir.f32_bits(0xff800000), inf)?;
        let res_x_inf = ir.sel_f(y_lt_zero, inf_neg_y, inf_pos_y)?;

        // Precedence: x == 0 -> y == Inf -> x == Inf.
        // Note: pow(+-0, -Inf) = +Inf, pow(+-0, +Inf) = +0 -> `res_x_zero` handles
        // both because `y_is_odd` is false when `y` is Inf.
        let s1 = ir.sel_f(y_is_inf, res_y_inf, res_x_inf)?;
        let s2 = ir.sel_f(x_is_zero, res_x_zero, s1)?;
        ir.ret(s2)?;

        // Core finite non-zero x, finite non-zero y.
        ir.pos(bb_core);
        let x_neg = ir.fcmp(FloatPredicate::OLT, x, zero)?;
        let y_trunc_c = ir.trunc_f32(y)?;
        let y_int_c = ir.fcmp(FloatPredicate::OEQ, y_trunc_c, y)?;
        let bad_neg = ir.and(x_neg, ir.not(y_int_c)?)?;
        let bb_bad = self.ctx.append_basic_block(f, "bad_neg");
        let bb_calc = self.ctx.append_basic_block(f, "calc");
        ir.br_cond(bad_neg, bb_bad, bb_calc)?;

        ir.pos(bb_bad);
        ir.ret(qnan)?;

        ir.pos(bb_calc);
        let y_half_c = ir.fmul(y, ir.f32(0.5))?;
        let y_odd_c = ir.fcmp(
            FloatPredicate::ONE,
            ir.fmul(ir.trunc_f32(y_half_c)?, ir.f32(2.0))?,
            y,
        )?;
        let neg_result = ir.and(x_neg, y_odd_c)?;

        // Double-float log2(|x|) = (lhi, llo) accurate to ~44 bits.
        let (e_f, mh, ml) = emit_log_decomp_f32(&ir, ax)?;
        let (lhi0, llo0) = emit_log2_combine_f32(&ir, e_f, mh, ml)?;
        let (lhi, llo) = fast_two_sum_f32(&ir, lhi0, llo0)?;

        // Double-float product p = y * (lhi + llo).
        let p_hi = ir.fmul(y, lhi)?;
        let bb_ov = self.ctx.append_basic_block(f, "ov");
        let bb_exp = self.ctx.append_basic_block(f, "exp");
        let too_big = ir.fcmp(FloatPredicate::OGE, p_hi, ir.f32(129.0))?;
        let too_small = ir.fcmp(FloatPredicate::OLE, p_hi, ir.f32(-151.0))?;
        ir.br_cond(ir.or(too_big, too_small)?, bb_ov, bb_exp)?;

        ir.pos(bb_ov);
        let mag_ov = ir.sel_f(too_big, inf, zero)?;
        let signed_ov = ir.sel_f(neg_result, ir.fneg(mag_ov)?, mag_ov)?;
        ir.ret(signed_ov)?;

        ir.pos(bb_exp);
        let p_lo = ir.fma_f32(y, llo, ir.fma_f32(y, lhi, ir.fneg(p_hi)?)?)?;
        let k = ir.rint_f32(p_hi)?;
        let r = ir.fadd(ir.fsub(p_hi, k)?, p_lo)?;
        let ki = ir.fptosi_i32(k)?;
        let poly = emit_exp2_poly_f32(&ir, r)?;
        let mag = ir.ldexp_f32(poly, ki)?;
        let signed = ir.sel_f(neg_result, ir.fneg(mag)?, mag)?;
        ir.ret(signed)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // f64 exponentials: exp2, exp, expm1
    // -------------------------------------------------------------------------

    fn emit_exp2(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_exp2", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_norm = self.ctx.append_basic_block(f, "norm");
        let bb_spec = self.ctx.append_basic_block(f, "spec");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let in_hi = ir.fcmp(FloatPredicate::OLT, x, ir.f64(1024.0))?;
        let in_lo = ir.fcmp(FloatPredicate::OGT, x, ir.f64(-1075.0))?;
        ir.br_cond(ir.and(in_hi, in_lo)?, bb_norm, bb_spec)?;

        ir.pos(bb_spec);
        let is_nan = ir.is_nan(x)?;
        let is_ov = ir.fcmp(FloatPredicate::OGE, x, ir.f64(1024.0))?;
        let ov_or_zero = ir.sel_f(is_ov, ir.f64_bits(0x7ff0000000000000), ir.f64(0.0))?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, ov_or_zero)?)?;

        ir.pos(bb_norm);
        let k = ir.rint_f64(x)?;
        let r = ir.fsub(x, k)?;
        let ki = ir.fptosi_i32(k)?;
        let p = emit_exp2_poly_f64(&ir, r)?;
        ir.ret(ir.ldexp_f64(p, ki)?)?;
        Ok(f)
    }

    fn emit_exp(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_exp", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_norm = self.ctx.append_basic_block(f, "norm");
        let bb_spec = self.ctx.append_basic_block(f, "spec");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        // 0x40862e42fefa39f0 is the smallest f64 where e^x overflows DBL_MAX.
        let hi_lim = ir.f64_bits(0x40862e42fefa39f0);
        let lo_lim = ir.f64(-746.0);
        let in_hi = ir.fcmp(FloatPredicate::OLT, x, hi_lim)?;
        let in_lo = ir.fcmp(FloatPredicate::OGT, x, lo_lim)?;
        ir.br_cond(ir.and(in_hi, in_lo)?, bb_norm, bb_spec)?;

        ir.pos(bb_spec);
        let is_nan = ir.is_nan(x)?;
        let is_ov = ir.fcmp(FloatPredicate::OGE, x, hi_lim)?;
        let ov_or_zero = ir.sel_f(is_ov, ir.f64_bits(0x7ff0000000000000), ir.f64(0.0))?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, ov_or_zero)?)?;

        ir.pos(bb_norm);
        let k = ir.rint_f64(ir.fmul(x, ir.f64_bits(0x3ff71547652b82fe))?)?;
        let nk = ir.fneg(k)?;
        let r1 = ir.fma_f64(nk, ir.f64_bits(0x3fe62e42fefa39ef), x)?;
        let r = ir.fma_f64(nk, ir.f64_bits(0x3c7abc9e3b39803f), r1)?;
        let ki = ir.fptosi_i32(k)?;
        let q = emit_expm1_poly_f64(&ir, r)?;
        let p = ir.fadd(ir.f64(1.0), q)?;
        ir.ret(ir.ldexp_f64(p, ki)?)?;
        Ok(f)
    }

    fn emit_expm1(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_expm1", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_chk = self.ctx.append_basic_block(f, "chk");
        let bb_small = self.ctx.append_basic_block(f, "small");
        let bb_gen = self.ctx.append_basic_block(f, "gen");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let hi_lim = ir.f64_bits(0x40862e42fefa39f0);
        let lo_lim = ir.f64(-38.0);
        let in_hi = ir.fcmp(FloatPredicate::OLT, x, hi_lim)?;
        let in_lo = ir.fcmp(FloatPredicate::OGT, x, lo_lim)?;
        ir.br_cond(ir.and(in_hi, in_lo)?, bb_chk, bb_spec)?;

        ir.pos(bb_spec);
        let is_nan = ir.is_nan(x)?;
        let is_ov = ir.fcmp(FloatPredicate::OGE, x, hi_lim)?;
        let ov_or_m1 = ir.sel_f(is_ov, ir.f64_bits(0x7ff0000000000000), ir.f64(-1.0))?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, ov_or_m1)?)?;

        ir.pos(bb_chk);
        let ax = ir.fabs_f64(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLE, ax, ir.f64(0.34657359027997264))?,
            bb_small,
            bb_gen,
        )?;

        ir.pos(bb_small);
        let is_zero = ir.fcmp(FloatPredicate::OEQ, x, ir.f64(0.0))?;
        let q = emit_expm1_poly_f64(&ir, x)?;
        ir.ret(ir.sel_f(is_zero, x, q)?)?;

        ir.pos(bb_gen);
        let k = ir.rint_f64(ir.fmul(x, ir.f64_bits(0x3ff71547652b82fe))?)?;
        let nk = ir.fneg(k)?;
        let r1 = ir.fma_f64(nk, ir.f64_bits(0x3fe62e42fefa39ef), x)?;
        let r = ir.fma_f64(nk, ir.f64_bits(0x3c7abc9e3b39803f), r1)?;
        let ki = ir.fptosi_i32(k)?;
        let q = emit_expm1_poly_f64(&ir, r)?;
        let is_big = ir.icmp(IntPredicate::SGE, ki, ir.i32(54))?;
        let big_res = ir.ldexp_f64(ir.fadd(ir.f64(1.0), q)?, ki)?;
        let t = ir.ldexp_f64(ir.f64(1.0), ki)?;
        let t_m1 = ir.fsub(t, ir.f64(1.0))?;
        let mid_res = ir.fma_f64(q, t, t_m1)?;
        ir.ret(ir.sel_f(is_big, big_res, mid_res)?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // f64 logarithms: log, log2, log10, log1p
    // -------------------------------------------------------------------------

    fn emit_log_family_f64(&self, base: LogBase) -> CodegenResult<FunctionValue<'nv>> {
        let name = match base {
            LogBase::E => "__agk_math_log",
            LogBase::Two => "__agk_math_log2",
            LogBase::Ten => "__agk_math_log10",
        };
        let f = self.add_internal_fn(name, sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_norm = self.ctx.append_basic_block(f, "norm");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let gt_zero = ir.fcmp(FloatPredicate::OGT, x, ir.f64(0.0))?;
        let lt_inf = ir.fcmp(FloatPredicate::OLT, x, ir.f64_bits(0x7ff0000000000000))?;
        ir.br_cond(ir.and(gt_zero, lt_inf)?, bb_norm, bb_spec)?;

        ir.pos(bb_spec);
        let is_zero = ir.fcmp(FloatPredicate::OEQ, x, ir.f64(0.0))?;
        let is_pinf = ir.fcmp(FloatPredicate::OEQ, x, ir.f64_bits(0x7ff0000000000000))?;
        let is_nan = ir.is_nan(x)?;
        let r0 = ir.sel_f(is_nan, ir.fadd(x, x)?, ir.f64_bits(0x7ff8000000000000))?;
        let r1 = ir.sel_f(is_pinf, x, r0)?;
        let r2 = ir.sel_f(is_zero, ir.f64_bits(0xfff0000000000000), r1)?;
        ir.ret(r2)?;

        ir.pos(bb_norm);
        let (e_f, mh, ml) = emit_log_decomp_f64(&ir, x)?;
        let res = match base {
            LogBase::E => {
                // LN2 = 0x3fe62e42fefa3800 + 0x3d2ef35793c76730 (bottom 11 bits zero -> exact * e_f).
                let lo = ir.fma_f64(e_f, ir.f64_bits(0x3d2ef35793c76730), ir.fadd(mh, ml)?)?;
                ir.fma_f64(e_f, ir.f64_bits(0x3fe62e42fefa3800), lo)?
            }
            LogBase::Two => {
                let (lhi, llo) = emit_log2_combine_f64(&ir, e_f, mh, ml)?;
                ir.fadd(lhi, llo)?
            }
            LogBase::Ten => {
                let qhi = ir.fmul(mh, ir.f64_bits(0x3fdbcb7b1526e50e))?;
                let qerr = ir.fma_f64(mh, ir.f64_bits(0x3fdbcb7b1526e50e), ir.fneg(qhi)?)?;
                let qlo = ir.fadd(
                    qerr,
                    ir.fma_f64(
                        mh,
                        ir.f64_bits(0x3c695355baaafad3),
                        ir.fmul(ml, ir.f64_bits(0x3fdbcb7b1526e50e))?,
                    )?,
                )?;
                let e_hi = ir.fmul(e_f, ir.f64_bits(0x3fd34413509f7800))?;
                let e_lo = ir.fmul(e_f, ir.f64_bits(0x3d1fef311f12b358))?;
                let (shi, slo) = two_sum_f64(&ir, e_hi, qhi)?;
                ir.fadd(shi, ir.fadd(slo, ir.fadd(e_lo, qlo)?)?)?
            }
        };
        ir.ret(res)?;
        Ok(f)
    }

    fn emit_log1p(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let log_fn = self.get_or_emit(DeviceMathFn::Log)?;
        let f = self.add_internal_fn("__agk_math_log1p", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_chk = self.ctx.append_basic_block(f, "chk");
        let bb_small = self.ctx.append_basic_block(f, "small");
        let bb_gen = self.ctx.append_basic_block(f, "gen");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let gt_m1 = ir.fcmp(FloatPredicate::OGT, x, ir.f64(-1.0))?;
        let lt_inf = ir.fcmp(FloatPredicate::OLT, x, ir.f64_bits(0x7ff0000000000000))?;
        ir.br_cond(ir.and(gt_m1, lt_inf)?, bb_chk, bb_spec)?;

        ir.pos(bb_spec);
        let is_m1 = ir.fcmp(FloatPredicate::OEQ, x, ir.f64(-1.0))?;
        let is_pinf = ir.fcmp(FloatPredicate::OEQ, x, ir.f64_bits(0x7ff0000000000000))?;
        let is_nan = ir.is_nan(x)?;
        let r0 = ir.sel_f(is_nan, ir.fadd(x, x)?, ir.f64_bits(0x7ff8000000000000))?;
        let r1 = ir.sel_f(is_pinf, x, r0)?;
        let r2 = ir.sel_f(is_m1, ir.f64_bits(0xfff0000000000000), r1)?;
        ir.ret(r2)?;

        ir.pos(bb_chk);
        let ge_lo = ir.fcmp(FloatPredicate::OGE, x, ir.f64(-0.2928932188134525))?;
        let le_hi = ir.fcmp(FloatPredicate::OLE, x, ir.f64(0.414213562373095))?;
        ir.br_cond(ir.and(ge_lo, le_hi)?, bb_small, bb_gen)?;

        ir.pos(bb_small);
        let is_zero = ir.fcmp(FloatPredicate::OEQ, x, ir.f64(0.0))?;
        let (mh, ml) = emit_ln1p_hilo(&ir, x)?;
        ir.ret(ir.sel_f(is_zero, x, ir.fadd(mh, ml)?)?)?;

        ir.pos(bb_gen);
        let u = ir.fadd(ir.f64(1.0), x)?;
        let lu = ir.call_fn_f(log_fn, &[u.into()])?;
        let is_big = ir.fcmp(FloatPredicate::OGE, x, ir.f64(9007199254740992.0))?;
        let ge_one = ir.fcmp(FloatPredicate::OGE, x, ir.f64(1.0))?;
        let c_hi = ir.fadd(ir.fsub(x, u)?, ir.f64(1.0))?;
        let c_lo = ir.fadd(ir.fsub(ir.f64(1.0), u)?, x)?;
        let c = ir.sel_f(ge_one, c_hi, c_lo)?;
        let adj = ir.fadd(lu, ir.fdiv(c, u)?)?;
        ir.ret(ir.sel_f(is_big, lu, adj)?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // f64 power: pow(x, y) (double-double log2 + FMA TwoProd + exp2)
    // -------------------------------------------------------------------------

    fn emit_pow(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_pow", sig_fn_type(self.ctx, MathSig::F64Binary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_not_trivial = self.ctx.append_basic_block(f, "not_trivial");
        let bb_non_nan = self.ctx.append_basic_block(f, "non_nan");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_core = self.ctx.append_basic_block(f, "core");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let y = f.get_nth_param(1).unwrap().into_float_value();
        let one = ir.f64(1.0);
        let zero = ir.f64(0.0);
        let inf = ir.f64_bits(0x7ff0000000000000);
        let qnan = ir.f64_bits(0x7ff8000000000000);

        let x_is_one = ir.fcmp(FloatPredicate::OEQ, x, one)?;
        let y_is_zero = ir.fcmp(FloatPredicate::OEQ, y, zero)?;
        let bb_ret_one = self.ctx.append_basic_block(f, "ret_one");
        ir.br_cond(ir.or(x_is_one, y_is_zero)?, bb_ret_one, bb_not_trivial)?;
        ir.pos(bb_ret_one);
        ir.ret(one)?;

        ir.pos(bb_not_trivial);
        let any_nan = ir.fcmp(FloatPredicate::UNO, x, y)?;
        let bb_ret_nan = self.ctx.append_basic_block(f, "ret_nan");
        ir.br_cond(any_nan, bb_ret_nan, bb_non_nan)?;
        ir.pos(bb_ret_nan);
        ir.ret(ir.fadd(x, y)?)?;

        ir.pos(bb_non_nan);
        let ax = ir.fabs_f64(x)?;
        let ay = ir.fabs_f64(y)?;
        let x_is_zero = ir.fcmp(FloatPredicate::OEQ, ax, zero)?;
        let x_is_inf = ir.fcmp(FloatPredicate::OEQ, ax, inf)?;
        let y_is_inf = ir.fcmp(FloatPredicate::OEQ, ay, inf)?;
        ir.br_cond(
            ir.or(ir.or(x_is_zero, x_is_inf)?, y_is_inf)?,
            bb_spec,
            bb_core,
        )?;

        ir.pos(bb_spec);
        let y_lt_zero = ir.fcmp(FloatPredicate::OLT, y, zero)?;
        let y_finite = ir.fcmp(FloatPredicate::OLT, ay, inf)?;
        let y_is_int = ir.and(y_finite, ir.fcmp(FloatPredicate::OEQ, ir.trunc_f64(y)?, y)?)?;
        let y_half = ir.fmul(y, ir.f64(0.5))?;
        let y_is_odd = ir.and(
            y_is_int,
            ir.fcmp(
                FloatPredicate::ONE,
                ir.fmul(ir.trunc_f64(y_half)?, ir.f64(2.0))?,
                y,
            )?,
        )?;

        let z_neg_y = ir.sel_f(y_is_odd, ir.copysign_f64(inf, x)?, inf)?;
        let z_pos_y = ir.sel_f(y_is_odd, ir.copysign_f64(zero, x)?, zero)?;
        let res_x_zero = ir.sel_f(y_lt_zero, z_neg_y, z_pos_y)?;

        let ax_eq_1 = ir.fcmp(FloatPredicate::OEQ, ax, one)?;
        let ax_lt_1 = ir.fcmp(FloatPredicate::OLT, ax, one)?;
        let res_y_inf_non1 = ir.sel_f(
            y_lt_zero,
            ir.sel_f(ax_lt_1, inf, zero)?,
            ir.sel_f(ax_lt_1, zero, inf)?,
        )?;
        let res_y_inf = ir.sel_f(ax_eq_1, one, res_y_inf_non1)?;

        let x_is_neg = ir.fcmp(FloatPredicate::OLT, x, zero)?;
        let neg_odd = ir.and(x_is_neg, y_is_odd)?;
        let inf_neg_y = ir.sel_f(neg_odd, ir.f64(-0.0), zero)?;
        let inf_pos_y = ir.sel_f(neg_odd, ir.f64_bits(0xfff0000000000000), inf)?;
        let res_x_inf = ir.sel_f(y_lt_zero, inf_neg_y, inf_pos_y)?;

        let s1 = ir.sel_f(y_is_inf, res_y_inf, res_x_inf)?;
        ir.ret(ir.sel_f(x_is_zero, res_x_zero, s1)?)?;

        ir.pos(bb_core);
        let x_neg = ir.fcmp(FloatPredicate::OLT, x, zero)?;
        let y_int_c = ir.fcmp(FloatPredicate::OEQ, ir.trunc_f64(y)?, y)?;
        let bad_neg = ir.and(x_neg, ir.not(y_int_c)?)?;
        let bb_bad = self.ctx.append_basic_block(f, "bad_neg");
        let bb_calc = self.ctx.append_basic_block(f, "calc");
        ir.br_cond(bad_neg, bb_bad, bb_calc)?;

        ir.pos(bb_bad);
        ir.ret(qnan)?;

        ir.pos(bb_calc);
        let y_half_c = ir.fmul(y, ir.f64(0.5))?;
        let y_odd_c = ir.fcmp(
            FloatPredicate::ONE,
            ir.fmul(ir.trunc_f64(y_half_c)?, ir.f64(2.0))?,
            y,
        )?;
        let neg_result = ir.and(x_neg, y_odd_c)?;

        let (e_f, mh, ml) = emit_log_decomp_f64(&ir, ax)?;
        let (lhi0, llo0) = emit_log2_combine_f64(&ir, e_f, mh, ml)?;
        let (lhi, llo) = fast_two_sum_f64(&ir, lhi0, llo0)?;

        let p_hi = ir.fmul(y, lhi)?;
        let bb_ov = self.ctx.append_basic_block(f, "ov");
        let bb_exp = self.ctx.append_basic_block(f, "exp");
        let too_big = ir.fcmp(FloatPredicate::OGE, p_hi, ir.f64(1025.0))?;
        let too_small = ir.fcmp(FloatPredicate::OLE, p_hi, ir.f64(-1076.0))?;
        ir.br_cond(ir.or(too_big, too_small)?, bb_ov, bb_exp)?;

        ir.pos(bb_ov);
        let mag_ov = ir.sel_f(too_big, inf, zero)?;
        ir.ret(ir.sel_f(neg_result, ir.fneg(mag_ov)?, mag_ov)?)?;

        ir.pos(bb_exp);
        let p_lo = ir.fma_f64(y, llo, ir.fma_f64(y, lhi, ir.fneg(p_hi)?)?)?;
        let k = ir.rint_f64(p_hi)?;
        let r = ir.fadd(ir.fsub(p_hi, k)?, p_lo)?;
        let ki = ir.fptosi_i32(k)?;
        let poly = emit_exp2_poly_f64(&ir, r)?;
        let mag = ir.ldexp_f64(poly, ki)?;
        ir.ret(ir.sel_f(neg_result, ir.fneg(mag)?, mag)?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // Hyperbolic & inverse hyperbolic (f32 and f64)
    // -------------------------------------------------------------------------

    fn emit_tanhf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let expm1f = self.get_or_emit(DeviceMathFn::Expm1f)?;
        let f = self.add_internal_fn("__agk_math_tanhf", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_small = self.ctx.append_basic_block(f, "small");
        let bb_sat = self.ctx.append_basic_block(f, "sat");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f32(9.1))?,
            bb_small,
            bb_sat,
        )?;

        ir.pos(bb_sat);
        let is_nan = ir.is_nan(x)?;
        let sat = ir.copysign_f32(ir.f32(1.0), x)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, sat)?)?;

        ir.pos(bb_small);
        let t = ir.call_fn_f(expm1f, &[ir.fmul(ir.f32(2.0), ax)?.into()])?;
        let mag = ir.fdiv(t, ir.fadd(t, ir.f32(2.0))?)?;
        ir.ret(ir.copysign_f32(mag, x)?)?;
        Ok(f)
    }

    fn emit_sinhf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let expm1f = self.get_or_emit(DeviceMathFn::Expm1f)?;
        let expf = self.get_or_emit(DeviceMathFn::Expf)?;
        let f = self.add_internal_fn("__agk_math_sinhf", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_mid = self.ctx.append_basic_block(f, "mid");
        let bb_big = self.ctx.append_basic_block(f, "big");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f32(88.0))?,
            bb_mid,
            bb_big,
        )?;

        ir.pos(bb_mid);
        let t = ir.call_fn_f(expm1f, &[ax.into()])?;
        let mag = ir.fmul(
            ir.f32(0.5),
            ir.fadd(t, ir.fdiv(t, ir.fadd(t, ir.f32(1.0))?)?)?,
        )?;
        ir.ret(ir.copysign_f32(mag, x)?)?;

        ir.pos(bb_big);
        let is_nan = ir.is_nan(x)?;
        let h = ir.call_fn_f(expf, &[ir.fmul(ax, ir.f32(0.5))?.into()])?;
        let mag = ir.fmul(ir.fmul(ir.f32(0.5), h)?, h)?;
        let signed = ir.copysign_f32(mag, x)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, signed)?)?;
        Ok(f)
    }

    fn emit_coshf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let expf = self.get_or_emit(DeviceMathFn::Expf)?;
        let f = self.add_internal_fn("__agk_math_coshf", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_mid = self.ctx.append_basic_block(f, "mid");
        let bb_big = self.ctx.append_basic_block(f, "big");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f32(88.0))?,
            bb_mid,
            bb_big,
        )?;

        ir.pos(bb_mid);
        let e = ir.call_fn_f(expf, &[ax.into()])?;
        let res = ir.fmul(ir.f32(0.5), ir.fadd(e, ir.fdiv(ir.f32(1.0), e)?)?)?;
        ir.ret(res)?;

        ir.pos(bb_big);
        let is_nan = ir.is_nan(x)?;
        let h = ir.call_fn_f(expf, &[ir.fmul(ax, ir.f32(0.5))?.into()])?;
        let mag = ir.fmul(ir.fmul(ir.f32(0.5), h)?, h)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, mag)?)?;
        Ok(f)
    }

    fn emit_asinhf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let logf = self.get_or_emit(DeviceMathFn::Logf)?;
        let log1pf = self.get_or_emit(DeviceMathFn::Log1pf)?;
        let f = self.add_internal_fn(
            "__agk_math_asinhf",
            sig_fn_type(self.ctx, MathSig::F32Unary),
        );
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_big = self.ctx.append_basic_block(f, "big");
        let bb_chk_mid = self.ctx.append_basic_block(f, "chk_mid");
        let bb_mid = self.ctx.append_basic_block(f, "mid");
        let bb_small = self.ctx.append_basic_block(f, "small");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        let is_big = ir.fcmp(FloatPredicate::UGE, ax, ir.f32(8192.0))?;
        ir.br_cond(is_big, bb_big, bb_chk_mid)?;

        ir.pos(bb_big);
        let is_nan = ir.is_nan(x)?;
        let is_inf = ir.fcmp(FloatPredicate::OEQ, ax, ir.f32_bits(0x7f800000))?;
        let lx = ir.call_fn_f(logf, &[ax.into()])?;
        let mag = ir.fadd(lx, ir.f32_bits(0x3f317218))?;
        let r0 = ir.sel_f(is_inf, ax, mag)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, ir.copysign_f32(r0, x)?)?)?;

        ir.pos(bb_chk_mid);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OGT, ax, ir.f32(2.0))?,
            bb_mid,
            bb_small,
        )?;

        ir.pos(bb_mid);
        let s = ir.sqrt_f32(ir.fma_f32(ax, ax, ir.f32(1.0))?)?;
        let arg = ir.fadd(
            ir.fmul(ir.f32(2.0), ax)?,
            ir.fdiv(ir.f32(1.0), ir.fadd(s, ax)?)?,
        )?;
        let mag = ir.call_fn_f(logf, &[arg.into()])?;
        ir.ret(ir.copysign_f32(mag, x)?)?;

        ir.pos(bb_small);
        let x2 = ir.fmul(ax, ax)?;
        let denom = ir.fadd(ir.f32(1.0), ir.sqrt_f32(ir.fadd(ir.f32(1.0), x2)?)?)?;
        let arg = ir.fadd(ax, ir.fdiv(x2, denom)?)?;
        let mag = ir.call_fn_f(log1pf, &[arg.into()])?;
        ir.ret(ir.copysign_f32(mag, x)?)?;
        Ok(f)
    }

    fn emit_acoshf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let logf = self.get_or_emit(DeviceMathFn::Logf)?;
        let log1pf = self.get_or_emit(DeviceMathFn::Log1pf)?;
        let f = self.add_internal_fn(
            "__agk_math_acoshf",
            sig_fn_type(self.ctx, MathSig::F32Unary),
        );
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_big = self.ctx.append_basic_block(f, "big");
        let bb_chk_mid = self.ctx.append_basic_block(f, "chk_mid");
        let bb_mid = self.ctx.append_basic_block(f, "mid");
        let bb_small = self.ctx.append_basic_block(f, "small");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let lt_one = ir.fcmp(FloatPredicate::ULT, x, ir.f32(1.0))?;
        let bb_ok = self.ctx.append_basic_block(f, "ok");
        ir.br_cond(lt_one, bb_bad, bb_ok)?;

        ir.pos(bb_bad);
        let is_nan = ir.is_nan(x)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, ir.f32_bits(0x7fc00000))?)?;

        ir.pos(bb_ok);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OGE, x, ir.f32(8192.0))?,
            bb_big,
            bb_chk_mid,
        )?;

        ir.pos(bb_big);
        let is_inf = ir.fcmp(FloatPredicate::OEQ, x, ir.f32_bits(0x7f800000))?;
        let lx = ir.call_fn_f(logf, &[x.into()])?;
        ir.ret(ir.sel_f(is_inf, x, ir.fadd(lx, ir.f32_bits(0x3f317218))?)?)?;

        ir.pos(bb_chk_mid);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OGT, x, ir.f32(2.0))?,
            bb_mid,
            bb_small,
        )?;

        ir.pos(bb_mid);
        let s = ir.sqrt_f32(ir.fma_f32(x, x, ir.f32(-1.0))?)?;
        let arg = ir.fsub(
            ir.fmul(ir.f32(2.0), x)?,
            ir.fdiv(ir.f32(1.0), ir.fadd(x, s)?)?,
        )?;
        ir.ret(ir.call_fn_f(logf, &[arg.into()])?)?;

        ir.pos(bb_small);
        let t = ir.fsub(x, ir.f32(1.0))?;
        let s = ir.sqrt_f32(ir.fma_f32(t, t, ir.fmul(ir.f32(2.0), t)?)?)?;
        ir.ret(ir.call_fn_f(log1pf, &[ir.fadd(t, s)?.into()])?)?;
        Ok(f)
    }

    fn emit_atanhf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let log1pf = self.get_or_emit(DeviceMathFn::Log1pf)?;
        let f = self.add_internal_fn(
            "__agk_math_atanhf",
            sig_fn_type(self.ctx, MathSig::F32Unary),
        );
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_ok = self.ctx.append_basic_block(f, "ok");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f32(1.0))?,
            bb_ok,
            bb_spec,
        )?;

        ir.pos(bb_spec);
        let is_one = ir.fcmp(FloatPredicate::OEQ, ax, ir.f32(1.0))?;
        let is_nan = ir.is_nan(x)?;
        let r0 = ir.sel_f(is_nan, ir.fadd(x, x)?, ir.f32_bits(0x7fc00000))?;
        let r1 = ir.sel_f(is_one, ir.copysign_f32(ir.f32_bits(0x7f800000), x)?, r0)?;
        ir.ret(r1)?;

        ir.pos(bb_ok);
        let arg = ir.fdiv(ir.fmul(ir.f32(2.0), ax)?, ir.fsub(ir.f32(1.0), ax)?)?;
        let mag = ir.fmul(ir.f32(0.5), ir.call_fn_f(log1pf, &[arg.into()])?)?;
        ir.ret(ir.copysign_f32(mag, x)?)?;
        Ok(f)
    }

    fn emit_tanh(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let expm1 = self.get_or_emit(DeviceMathFn::Expm1)?;
        let f = self.add_internal_fn("__agk_math_tanh", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_small = self.ctx.append_basic_block(f, "small");
        let bb_sat = self.ctx.append_basic_block(f, "sat");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f64(20.0))?,
            bb_small,
            bb_sat,
        )?;

        ir.pos(bb_sat);
        let is_nan = ir.is_nan(x)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, ir.copysign_f64(ir.f64(1.0), x)?)?)?;

        ir.pos(bb_small);
        let t = ir.call_fn_f(expm1, &[ir.fmul(ir.f64(2.0), ax)?.into()])?;
        let mag = ir.fdiv(t, ir.fadd(t, ir.f64(2.0))?)?;
        ir.ret(ir.copysign_f64(mag, x)?)?;
        Ok(f)
    }

    fn emit_sinh(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let expm1 = self.get_or_emit(DeviceMathFn::Expm1)?;
        let exp = self.get_or_emit(DeviceMathFn::Exp)?;
        let f = self.add_internal_fn("__agk_math_sinh", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_mid = self.ctx.append_basic_block(f, "mid");
        let bb_big = self.ctx.append_basic_block(f, "big");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f64(709.0))?,
            bb_mid,
            bb_big,
        )?;

        ir.pos(bb_mid);
        let t = ir.call_fn_f(expm1, &[ax.into()])?;
        let mag = ir.fmul(
            ir.f64(0.5),
            ir.fadd(t, ir.fdiv(t, ir.fadd(t, ir.f64(1.0))?)?)?,
        )?;
        ir.ret(ir.copysign_f64(mag, x)?)?;

        ir.pos(bb_big);
        let is_nan = ir.is_nan(x)?;
        let h = ir.call_fn_f(exp, &[ir.fmul(ax, ir.f64(0.5))?.into()])?;
        let mag = ir.fmul(ir.fmul(ir.f64(0.5), h)?, h)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, ir.copysign_f64(mag, x)?)?)?;
        Ok(f)
    }

    fn emit_cosh(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let exp = self.get_or_emit(DeviceMathFn::Exp)?;
        let f = self.add_internal_fn("__agk_math_cosh", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_mid = self.ctx.append_basic_block(f, "mid");
        let bb_big = self.ctx.append_basic_block(f, "big");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f64(709.0))?,
            bb_mid,
            bb_big,
        )?;

        ir.pos(bb_mid);
        let e = ir.call_fn_f(exp, &[ax.into()])?;
        ir.ret(ir.fmul(ir.f64(0.5), ir.fadd(e, ir.fdiv(ir.f64(1.0), e)?)?)?)?;

        ir.pos(bb_big);
        let is_nan = ir.is_nan(x)?;
        let h = ir.call_fn_f(exp, &[ir.fmul(ax, ir.f64(0.5))?.into()])?;
        let mag = ir.fmul(ir.fmul(ir.f64(0.5), h)?, h)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, mag)?)?;
        Ok(f)
    }

    fn emit_asinh(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let log = self.get_or_emit(DeviceMathFn::Log)?;
        let log1p = self.get_or_emit(DeviceMathFn::Log1p)?;
        let f = self.add_internal_fn("__agk_math_asinh", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_big = self.ctx.append_basic_block(f, "big");
        let bb_chk_mid = self.ctx.append_basic_block(f, "chk_mid");
        let bb_mid = self.ctx.append_basic_block(f, "mid");
        let bb_small = self.ctx.append_basic_block(f, "small");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::UGE, ax, ir.f64(268435456.0))?,
            bb_big,
            bb_chk_mid,
        )?;

        ir.pos(bb_big);
        let is_nan = ir.is_nan(x)?;
        let is_inf = ir.fcmp(FloatPredicate::OEQ, ax, ir.f64_bits(0x7ff0000000000000))?;
        let lx = ir.call_fn_f(log, &[ax.into()])?;
        let r0 = ir.sel_f(is_inf, ax, ir.fadd(lx, ir.f64_bits(0x3fe62e42fefa39ef))?)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, ir.copysign_f64(r0, x)?)?)?;

        ir.pos(bb_chk_mid);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OGT, ax, ir.f64(2.0))?,
            bb_mid,
            bb_small,
        )?;

        ir.pos(bb_mid);
        let s = ir.sqrt_f64(ir.fma_f64(ax, ax, ir.f64(1.0))?)?;
        let arg = ir.fadd(
            ir.fmul(ir.f64(2.0), ax)?,
            ir.fdiv(ir.f64(1.0), ir.fadd(s, ax)?)?,
        )?;
        ir.ret(ir.copysign_f64(ir.call_fn_f(log, &[arg.into()])?, x)?)?;

        ir.pos(bb_small);
        let x2 = ir.fmul(ax, ax)?;
        let denom = ir.fadd(ir.f64(1.0), ir.sqrt_f64(ir.fadd(ir.f64(1.0), x2)?)?)?;
        let arg = ir.fadd(ax, ir.fdiv(x2, denom)?)?;
        ir.ret(ir.copysign_f64(ir.call_fn_f(log1p, &[arg.into()])?, x)?)?;
        Ok(f)
    }

    fn emit_acosh(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let log = self.get_or_emit(DeviceMathFn::Log)?;
        let log1p = self.get_or_emit(DeviceMathFn::Log1p)?;
        let f = self.add_internal_fn("__agk_math_acosh", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_ok = self.ctx.append_basic_block(f, "ok");
        let bb_big = self.ctx.append_basic_block(f, "big");
        let bb_chk_mid = self.ctx.append_basic_block(f, "chk_mid");
        let bb_mid = self.ctx.append_basic_block(f, "mid");
        let bb_small = self.ctx.append_basic_block(f, "small");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        ir.br_cond(ir.fcmp(FloatPredicate::ULT, x, ir.f64(1.0))?, bb_bad, bb_ok)?;

        ir.pos(bb_bad);
        ir.ret(ir.sel_f(
            ir.is_nan(x)?,
            ir.fadd(x, x)?,
            ir.f64_bits(0x7ff8000000000000),
        )?)?;

        ir.pos(bb_ok);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OGE, x, ir.f64(268435456.0))?,
            bb_big,
            bb_chk_mid,
        )?;

        ir.pos(bb_big);
        let is_inf = ir.fcmp(FloatPredicate::OEQ, x, ir.f64_bits(0x7ff0000000000000))?;
        let lx = ir.call_fn_f(log, &[x.into()])?;
        ir.ret(ir.sel_f(is_inf, x, ir.fadd(lx, ir.f64_bits(0x3fe62e42fefa39ef))?)?)?;

        ir.pos(bb_chk_mid);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OGT, x, ir.f64(2.0))?,
            bb_mid,
            bb_small,
        )?;

        ir.pos(bb_mid);
        let s = ir.sqrt_f64(ir.fma_f64(x, x, ir.f64(-1.0))?)?;
        let arg = ir.fsub(
            ir.fmul(ir.f64(2.0), x)?,
            ir.fdiv(ir.f64(1.0), ir.fadd(x, s)?)?,
        )?;
        ir.ret(ir.call_fn_f(log, &[arg.into()])?)?;

        ir.pos(bb_small);
        let t = ir.fsub(x, ir.f64(1.0))?;
        let s = ir.sqrt_f64(ir.fma_f64(t, t, ir.fmul(ir.f64(2.0), t)?)?)?;
        ir.ret(ir.call_fn_f(log1p, &[ir.fadd(t, s)?.into()])?)?;
        Ok(f)
    }

    fn emit_atanh(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let log1p = self.get_or_emit(DeviceMathFn::Log1p)?;
        let f = self.add_internal_fn("__agk_math_atanh", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_ok = self.ctx.append_basic_block(f, "ok");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f64(1.0))?,
            bb_ok,
            bb_spec,
        )?;

        ir.pos(bb_spec);
        let is_one = ir.fcmp(FloatPredicate::OEQ, ax, ir.f64(1.0))?;
        let r0 = ir.sel_f(
            ir.is_nan(x)?,
            ir.fadd(x, x)?,
            ir.f64_bits(0x7ff8000000000000),
        )?;
        ir.ret(ir.sel_f(
            is_one,
            ir.copysign_f64(ir.f64_bits(0x7ff0000000000000), x)?,
            r0,
        )?)?;

        ir.pos(bb_ok);
        let arg = ir.fdiv(ir.fmul(ir.f64(2.0), ax)?, ir.fsub(ir.f64(1.0), ax)?)?;
        let mag = ir.fmul(ir.f64(0.5), ir.call_fn_f(log1p, &[arg.into()])?)?;
        ir.ret(ir.copysign_f64(mag, x)?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // cbrtf, cbrt, hypotf, hypot
    // -------------------------------------------------------------------------

    fn emit_cbrtf(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_cbrtf", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_norm = self.ctx.append_basic_block(f, "norm");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        let gt_zero = ir.fcmp(FloatPredicate::OGT, ax, ir.f32(0.0))?;
        let lt_inf = ir.fcmp(FloatPredicate::OLT, ax, ir.f32_bits(0x7f800000))?;
        ir.br_cond(ir.and(gt_zero, lt_inf)?, bb_norm, bb_spec)?;

        ir.pos(bb_spec);
        // Preserves +-0.0, +-Inf, and quiet NaN.
        ir.ret(ir.sel_f(ir.is_nan(x)?, ir.fadd(x, x)?, x)?)?;

        ir.pos(bb_norm);
        // Normalize subnormals by 2^24 (cbrt factor 2^-8), then reduce exponent
        // modulo 3 so `m` lies in [1, 8) and Halley never overflows/underflows.
        let is_sub = ir.fcmp(FloatPredicate::OLT, ax, ir.f32_bits(0x00800000))?;
        let ax_n = ir.sel_f(is_sub, ir.fmul(ax, ir.f32_bits(0x4b800000))?, ax)?;
        let sub_q = ir.sel_i(is_sub, ir.i32(-8), ir.i32(0))?;
        let ix = ir.f32_to_i32(ax_n)?;
        let e = ir.sub(ir.lshr(ix, ir.i32(23))?, ir.i32(127))?;
        // Shift into non-negative range before unsigned div by 3: e + 150 >= 0.
        let e_pos = ir.add(e, ir.i32(150))?;
        let q0 = ir.sub(ir.udiv(e_pos, ir.i32(3))?, ir.i32(50))?;
        let neg_3q0 = ir.mul(q0, ir.i32(-3))?;
        let m = ir.ldexp_f32(ax_n, neg_3q0)?;

        // Initial ~5-bit guess for m in [1, 8): bit-hack `im / 3 + 0x2a517d47`.
        let im = ir.f32_to_i32(m)?;
        let iy = ir.add(ir.udiv(im, ir.i32(3))?, ir.i32(0x2a517d47u32 as i32))?;
        let mut y = ir.i32_to_f32(iy)?;

        // 2 Halley iterations (5 -> 15 -> 45 bits), then one FMA-compensated
        // Newton residual step `y - (y^3 - m) / (3 * y^2)` for <= 1 ULP.
        let two = ir.f32(2.0);
        for _ in 0..2 {
            let y3 = ir.fmul(ir.fmul(y, y)?, y)?;
            let num = ir.fma_f32(two, m, y3)?;
            let den = ir.fma_f32(two, y3, m)?;
            y = ir.fmul(y, ir.fdiv(num, den)?)?;
        }
        let y2 = ir.fmul(y, y)?;
        let y2_lo = ir.fma_f32(y, y, ir.fneg(y2)?)?;
        let r_hi = ir.fma_f32(y, y2, ir.fneg(m)?)?;
        let res_err = ir.fma_f32(y, y2_lo, r_hi)?;
        y = ir.fsub(y, ir.fdiv(res_err, ir.fmul(ir.f32(3.0), y2)?)?)?;
        let q = ir.add(q0, sub_q)?;
        let res = ir.copysign_f32(ir.ldexp_f32(y, q)?, x)?;
        ir.ret(res)?;
        Ok(f)
    }

    fn emit_cbrt(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_cbrt", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_norm = self.ctx.append_basic_block(f, "norm");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        let gt_zero = ir.fcmp(FloatPredicate::OGT, ax, ir.f64(0.0))?;
        let lt_inf = ir.fcmp(FloatPredicate::OLT, ax, ir.f64_bits(0x7ff0000000000000))?;
        ir.br_cond(ir.and(gt_zero, lt_inf)?, bb_norm, bb_spec)?;

        ir.pos(bb_spec);
        ir.ret(ir.sel_f(ir.is_nan(x)?, ir.fadd(x, x)?, x)?)?;

        ir.pos(bb_norm);
        // Normalize subnormals by 2^54 (cbrt factor 2^-18).
        let is_sub = ir.fcmp(FloatPredicate::OLT, ax, ir.f64_bits(0x0010000000000000))?;
        let ax_n = ir.sel_f(is_sub, ir.fmul(ax, ir.f64_bits(0x4350000000000000))?, ax)?;
        let sub_q = ir.sel_i(is_sub, ir.i32(-18), ir.i32(0))?;
        let ix = ir.f64_to_i64(ax_n)?;
        let e64 = ir.sub(ir.lshr(ix, ir.i64(52))?, ir.i64(1023))?;
        let e = ir.trunc_i32(e64)?;
        // Shift into non-negative range before unsigned div by 3: e + 1080 >= 0.
        let e_pos = ir.add(e, ir.i32(1080))?;
        let q0 = ir.sub(ir.udiv(e_pos, ir.i32(3))?, ir.i32(360))?;
        let m = ir.ldexp_f64(ax_n, ir.mul(q0, ir.i32(-3))?)?;

        // Initial ~5-bit guess from top 32 bits of `m`.
        let m_hi = ir.trunc_i32(ir.lshr(ir.f64_to_i64(m)?, ir.i64(32))?)?;
        let y_hi = ir.add(ir.udiv(m_hi, ir.i32(3))?, ir.i32(0x2a9f7893u32 as i32))?;
        let mut y = ir.i64_to_f64(ir.shl(ir.zext_i64(y_hi)?, ir.i64(32))?)?;

        // 3 Halley iterations (5 -> 15 -> 45 -> 135 bits), then one FMA-compensated
        // Newton residual step `y - (y^3 - m) / (3 * y^2)` for <= 1 ULP.
        let two = ir.f64(2.0);
        for _ in 0..3 {
            let y3 = ir.fmul(ir.fmul(y, y)?, y)?;
            let num = ir.fma_f64(two, m, y3)?;
            let den = ir.fma_f64(two, y3, m)?;
            y = ir.fmul(y, ir.fdiv(num, den)?)?;
        }
        let y2 = ir.fmul(y, y)?;
        let y2_lo = ir.fma_f64(y, y, ir.fneg(y2)?)?;
        let r_hi = ir.fma_f64(y, y2, ir.fneg(m)?)?;
        let res_err = ir.fma_f64(y, y2_lo, r_hi)?;
        y = ir.fsub(y, ir.fdiv(res_err, ir.fmul(ir.f64(3.0), y2)?)?)?;
        let q = ir.add(q0, sub_q)?;
        ir.ret(ir.copysign_f64(ir.ldexp_f64(y, q)?, x)?)?;
        Ok(f)
    }

    fn emit_hypotf(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn(
            "__agk_math_hypotf",
            sig_fn_type(self.ctx, MathSig::F32Binary),
        );
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_norm = self.ctx.append_basic_block(f, "norm");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let y = f.get_nth_param(1).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        let ay = ir.fabs_f32(y)?;
        let inf = ir.f32_bits(0x7f800000);
        let x_inf = ir.fcmp(FloatPredicate::OEQ, ax, inf)?;
        let y_inf = ir.fcmp(FloatPredicate::OEQ, ay, inf)?;
        let any_inf = ir.or(x_inf, y_inf)?;
        let any_nan = ir.fcmp(FloatPredicate::UNO, ax, ay)?;
        ir.br_cond(ir.or(any_inf, any_nan)?, bb_spec, bb_norm)?;

        ir.pos(bb_spec);
        // IEEE-754: hypot(+-Inf, NaN) == +Inf.
        ir.ret(ir.sel_f(any_inf, inf, ir.fadd(x, y)?)?)?;

        ir.pos(bb_norm);
        let a_ge_b = ir.fcmp(FloatPredicate::OGE, ax, ay)?;
        let a = ir.sel_f(a_ge_b, ax, ay)?;
        let b = ir.sel_f(a_ge_b, ay, ax)?;
        let is_zero = ir.fcmp(FloatPredicate::OEQ, a, ir.f32(0.0))?;
        let bb_z = self.ctx.append_basic_block(f, "zero");
        let bb_calc = self.ctx.append_basic_block(f, "calc");
        ir.br_cond(is_zero, bb_z, bb_calc)?;

        ir.pos(bb_z);
        ir.ret(ir.f32(0.0))?;

        ir.pos(bb_calc);
        // Scale both operands by `2^-e_a` (with subnormals clamped to -126) so
        // `a_s * a_s` neither overflows nor underflows.
        let is_sub = ir.fcmp(FloatPredicate::OLT, a, ir.f32_bits(0x00800000))?;
        let raw_exp = ir.sub(ir.lshr(ir.f32_to_i32(a)?, ir.i32(23))?, ir.i32(127))?;
        let e = ir.sel_i(is_sub, ir.i32(-126), raw_exp)?;
        let neg_e = ir.sub(ir.i32(0), e)?;
        let a_s = ir.ldexp_f32(a, neg_e)?;
        let b_s = ir.ldexp_f32(b, neg_e)?;
        let sum_sq = ir.fma_f32(a_s, a_s, ir.fmul(b_s, b_s)?)?;
        let root = ir.sqrt_f32(sum_sq)?;
        ir.ret(ir.ldexp_f32(root, e)?)?;
        Ok(f)
    }

    fn emit_hypot(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn(
            "__agk_math_hypot",
            sig_fn_type(self.ctx, MathSig::F64Binary),
        );
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_norm = self.ctx.append_basic_block(f, "norm");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let y = f.get_nth_param(1).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        let ay = ir.fabs_f64(y)?;
        let inf = ir.f64_bits(0x7ff0000000000000);
        let any_inf = ir.or(
            ir.fcmp(FloatPredicate::OEQ, ax, inf)?,
            ir.fcmp(FloatPredicate::OEQ, ay, inf)?,
        )?;
        let any_nan = ir.fcmp(FloatPredicate::UNO, ax, ay)?;
        ir.br_cond(ir.or(any_inf, any_nan)?, bb_spec, bb_norm)?;

        ir.pos(bb_spec);
        ir.ret(ir.sel_f(any_inf, inf, ir.fadd(x, y)?)?)?;

        ir.pos(bb_norm);
        let a_ge_b = ir.fcmp(FloatPredicate::OGE, ax, ay)?;
        let a = ir.sel_f(a_ge_b, ax, ay)?;
        let b = ir.sel_f(a_ge_b, ay, ax)?;
        let bb_z = self.ctx.append_basic_block(f, "zero");
        let bb_calc = self.ctx.append_basic_block(f, "calc");
        ir.br_cond(ir.fcmp(FloatPredicate::OEQ, a, ir.f64(0.0))?, bb_z, bb_calc)?;

        ir.pos(bb_z);
        ir.ret(ir.f64(0.0))?;

        ir.pos(bb_calc);
        let is_sub = ir.fcmp(FloatPredicate::OLT, a, ir.f64_bits(0x0010000000000000))?;
        let raw_exp =
            ir.trunc_i32(ir.sub(ir.lshr(ir.f64_to_i64(a)?, ir.i64(52))?, ir.i64(1023))?)?;
        let e = ir.sel_i(is_sub, ir.i32(-1022), raw_exp)?;
        let neg_e = ir.sub(ir.i32(0), e)?;
        let a_s = ir.ldexp_f64(a, neg_e)?;
        let b_s = ir.ldexp_f64(b, neg_e)?;
        let root = ir.sqrt_f64(ir.fma_f64(a_s, a_s, ir.fmul(b_s, b_s)?)?)?;
        ir.ret(ir.ldexp_f64(root, e)?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // Inverse trigonometry: atanf, atan2f, asinf, acosf + f64 counterparts
    // -------------------------------------------------------------------------

    fn emit_atanf(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_atanf", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        ir.pos(self.ctx.append_basic_block(f, "entry"));
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let is_nan = ir.is_nan(x)?;
        let ax = ir.fabs_f32(x)?;

        let r2 = ir.fcmp(FloatPredicate::OGT, ax, ir.f32(2.41421356))?;
        let r1 = ir.fcmp(FloatPredicate::OGT, ax, ir.f32(0.41421356))?;

        let z_r2 = ir.fdiv(ir.f32(-1.0), ax)?;
        let z_r1 = ir.fdiv(ir.fsub(ax, ir.f32(1.0))?, ir.fadd(ax, ir.f32(1.0))?)?;
        let z = ir.sel_f(r2, z_r2, ir.sel_f(r1, z_r1, ax)?)?;

        let base_hi = ir.sel_f(
            r2,
            ir.f32_bits(0x3fc90fdb),
            ir.sel_f(r1, ir.f32_bits(0x3f490fdb), ir.f32(0.0))?,
        )?;
        let base_lo = ir.sel_f(
            r2,
            ir.f32_bits(0xb33bbd2e),
            ir.sel_f(r1, ir.f32_bits(0xb2bbbd2e), ir.f32(0.0))?,
        )?;

        let z2 = ir.fmul(z, z)?;
        let p = ir.horner_f32(
            z2,
            &[
                0x3d4ec592, 0xbdb0a224, 0x3de2bdd7, 0xbe12450c, 0x3e4cccbe, 0xbeaaaaab,
            ],
        )?;
        let poly = ir.fma_f32(ir.fmul(z, z2)?, p, z)?;
        let mag = ir.fadd(base_hi, ir.fadd(poly, base_lo)?)?;
        let signed = ir.copysign_f32(mag, x)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, signed)?)?;
        Ok(f)
    }

    fn emit_atan2f(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let atanf = self.get_or_emit(DeviceMathFn::Atanf)?;
        let f = self.add_internal_fn(
            "__agk_math_atan2f",
            sig_fn_type(self.ctx, MathSig::F32Binary),
        );
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_norm = self.ctx.append_basic_block(f, "norm");

        ir.pos(entry);
        let y = f.get_nth_param(0).unwrap().into_float_value();
        let x = f.get_nth_param(1).unwrap().into_float_value();
        let zero = ir.f32(0.0);
        let inf = ir.f32_bits(0x7f800000);
        let ax = ir.fabs_f32(x)?;
        let ay = ir.fabs_f32(y)?;
        let any_nan = ir.fcmp(FloatPredicate::UNO, x, y)?;
        let x_zero = ir.fcmp(FloatPredicate::OEQ, ax, zero)?;
        let y_zero = ir.fcmp(FloatPredicate::OEQ, ay, zero)?;
        let x_inf = ir.fcmp(FloatPredicate::OEQ, ax, inf)?;
        let y_inf = ir.fcmp(FloatPredicate::OEQ, ay, inf)?;
        let is_spec = ir.or(
            ir.or(any_nan, ir.or(x_zero, y_zero)?)?,
            ir.or(x_inf, y_inf)?,
        )?;
        ir.br_cond(is_spec, bb_spec, bb_norm)?;

        ir.pos(bb_spec);
        let pi = ir.f32_bits(0x40490fdb);
        let pi2 = ir.f32_bits(0x3fc90fdb);
        let pi4 = ir.f32_bits(0x3f490fdb);
        let pi34 = ir.f32_bits(0x4016cbe4);
        let x_sign = ir.icmp(IntPredicate::SLT, ir.f32_to_i32(x)?, ir.i32(0))?;
        let r_y_zero = ir.sel_f(x_sign, ir.copysign_f32(pi, y)?, y)?;
        let r_x_zero = ir.copysign_f32(pi2, y)?;
        let r_both_inf = ir.copysign_f32(ir.sel_f(x_sign, pi34, pi4)?, y)?;
        let r_y_inf = ir.copysign_f32(pi2, y)?;
        let r_x_inf = ir.copysign_f32(ir.sel_f(x_sign, pi, zero)?, y)?;

        let s0 = ir.sel_f(y_inf, ir.sel_f(x_inf, r_both_inf, r_y_inf)?, r_x_inf)?;
        let s1 = ir.sel_f(x_zero, r_x_zero, s0)?;
        let s2 = ir.sel_f(y_zero, r_y_zero, s1)?;
        ir.ret(ir.sel_f(any_nan, ir.fadd(x, y)?, s2)?)?;

        ir.pos(bb_norm);
        let a = ir.call_fn_f(atanf, &[ir.fdiv(ay, ax)?.into()])?;
        let x_neg = ir.fcmp(FloatPredicate::OLT, x, zero)?;
        let reflected = ir.fsub(
            ir.f32_bits(0x40490fdb),
            ir.fsub(a, ir.f32_bits(0xb3bbbd2e))?,
        )?;
        let mag = ir.sel_f(x_neg, reflected, a)?;
        ir.ret(ir.copysign_f32(mag, y)?)?;
        Ok(f)
    }

    fn get_or_emit_asin_small_f32(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        if let Some(f) = self.asin_small_f32 {
            return Ok(f);
        }
        let f = self.add_internal_fn(
            "__agk_math_asin_small_f32",
            sig_fn_type(self.ctx, MathSig::F32Unary),
        );
        let ir = self.ir();
        ir.pos(self.ctx.append_basic_block(f, "entry"));
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let x2 = ir.fmul(x, x)?;
        let p = ir.horner_f32(
            x2,
            &[
                0x3d09ff6a, 0x3c8c7c8f, 0x3cfec6d1, 0x3d36addd, 0x3d999a18, 0x3e2aaaaa,
            ],
        )?;
        let res = ir.fma_f32(ir.fmul(x, x2)?, p, x)?;
        ir.ret(res)?;
        self.asin_small_f32 = Some(f);
        Ok(f)
    }

    fn emit_asinf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let small = self.get_or_emit_asin_small_f32()?;
        let f = self.add_internal_fn("__agk_math_asinf", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_ok = self.ctx.append_basic_block(f, "ok");
        let bb_lo = self.ctx.append_basic_block(f, "lo");
        let bb_hi = self.ctx.append_basic_block(f, "hi");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLE, ax, ir.f32(1.0))?,
            bb_ok,
            bb_bad,
        )?;

        ir.pos(bb_bad);
        ir.ret(ir.sel_f(ir.is_nan(x)?, ir.fadd(x, x)?, ir.f32_bits(0x7fc00000))?)?;

        ir.pos(bb_ok);
        ir.br_cond(ir.fcmp(FloatPredicate::OLE, ax, ir.f32(0.5))?, bb_lo, bb_hi)?;

        ir.pos(bb_lo);
        ir.ret(ir.call_fn_f(small, &[x.into()])?)?;

        ir.pos(bb_hi);
        let s = ir.sqrt_f32(ir.fmul(ir.f32(0.5), ir.fsub(ir.f32(1.0), ax)?)?)?;
        let t = ir.fmul(ir.f32(2.0), ir.call_fn_f(small, &[s.into()])?)?;
        let mag = ir.fsub(
            ir.f32_bits(0x3fc90fdb),
            ir.fsub(t, ir.f32_bits(0xb33bbd2e))?,
        )?;
        ir.ret(ir.copysign_f32(mag, x)?)?;
        Ok(f)
    }

    fn emit_acosf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let small = self.get_or_emit_asin_small_f32()?;
        let f = self.add_internal_fn("__agk_math_acosf", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_ok = self.ctx.append_basic_block(f, "ok");
        let bb_pos = self.ctx.append_basic_block(f, "pos");
        let bb_chk_neg = self.ctx.append_basic_block(f, "chk_neg");
        let bb_neg = self.ctx.append_basic_block(f, "neg");
        let bb_mid = self.ctx.append_basic_block(f, "mid");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLE, ax, ir.f32(1.0))?,
            bb_ok,
            bb_bad,
        )?;

        ir.pos(bb_bad);
        ir.ret(ir.sel_f(ir.is_nan(x)?, ir.fadd(x, x)?, ir.f32_bits(0x7fc00000))?)?;

        ir.pos(bb_ok);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OGT, x, ir.f32(0.5))?,
            bb_pos,
            bb_chk_neg,
        )?;

        ir.pos(bb_pos);
        let s = ir.sqrt_f32(ir.fmul(ir.f32(0.5), ir.fsub(ir.f32(1.0), x)?)?)?;
        ir.ret(ir.fmul(ir.f32(2.0), ir.call_fn_f(small, &[s.into()])?)?)?;

        ir.pos(bb_chk_neg);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, x, ir.f32(-0.5))?,
            bb_neg,
            bb_mid,
        )?;

        ir.pos(bb_neg);
        let s = ir.sqrt_f32(ir.fmul(ir.f32(0.5), ir.fadd(ir.f32(1.0), x)?)?)?;
        let t = ir.fmul(ir.f32(2.0), ir.call_fn_f(small, &[s.into()])?)?;
        ir.ret(ir.fsub(
            ir.f32_bits(0x40490fdb),
            ir.fsub(t, ir.f32_bits(0xb3bbbd2e))?,
        )?)?;

        ir.pos(bb_mid);
        let t = ir.call_fn_f(small, &[x.into()])?;
        ir.ret(ir.fsub(
            ir.f32_bits(0x3fc90fdb),
            ir.fsub(t, ir.f32_bits(0xb33bbd2e))?,
        )?)?;
        Ok(f)
    }

    fn emit_atan(&self) -> CodegenResult<FunctionValue<'nv>> {
        let f = self.add_internal_fn("__agk_math_atan", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        ir.pos(self.ctx.append_basic_block(f, "entry"));
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let is_nan = ir.is_nan(x)?;
        let ax = ir.fabs_f64(x)?;

        let r2 = ir.fcmp(FloatPredicate::OGT, ax, ir.f64(2.414213562373095))?;
        let r1 = ir.fcmp(FloatPredicate::OGT, ax, ir.f64(0.41421356237309505))?;

        let z_r2 = ir.fdiv(ir.f64(-1.0), ax)?;
        let z_r1 = ir.fdiv(ir.fsub(ax, ir.f64(1.0))?, ir.fadd(ax, ir.f64(1.0))?)?;
        let z = ir.sel_f(r2, z_r2, ir.sel_f(r1, z_r1, ax)?)?;

        let base_hi = ir.sel_f(
            r2,
            ir.f64_bits(0x3ff921fb54442d18),
            ir.sel_f(r1, ir.f64_bits(0x3fe921fb54442d18), ir.f64(0.0))?,
        )?;
        let base_lo = ir.sel_f(
            r2,
            ir.f64_bits(0x3c91a62633145c07),
            ir.sel_f(r1, ir.f64_bits(0x3c81a62633145c07), ir.f64(0.0))?,
        )?;

        let z2 = ir.fmul(z, z)?;
        let p = ir.horner_f64(
            z2,
            &[
                0xbf8c81291cfc455f,
                0x3f9f5ef74d05428d,
                0xbfa503c4469943ac,
                0x3fa829ce3237ab26,
                0xbfaaebd1fa559894,
                0x3fae1d8e9bffe59d,
                0xbfb1110cee80b516,
                0x3fb3b13aea9e84b6,
                0xbfb745d173565149,
                0x3fbc71c71c6ddbfc,
                0xbfc24924924920ad,
                0x3fc9999999999997,
                0xbfd5555555555555,
            ],
        )?;
        let poly = ir.fma_f64(ir.fmul(z, z2)?, p, z)?;
        let mag = ir.fadd(base_hi, ir.fadd(poly, base_lo)?)?;
        ir.ret(ir.sel_f(is_nan, ir.fadd(x, x)?, ir.copysign_f64(mag, x)?)?)?;
        Ok(f)
    }

    fn emit_atan2(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let atan = self.get_or_emit(DeviceMathFn::Atan)?;
        let f = self.add_internal_fn(
            "__agk_math_atan2",
            sig_fn_type(self.ctx, MathSig::F64Binary),
        );
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_spec = self.ctx.append_basic_block(f, "spec");
        let bb_norm = self.ctx.append_basic_block(f, "norm");

        ir.pos(entry);
        let y = f.get_nth_param(0).unwrap().into_float_value();
        let x = f.get_nth_param(1).unwrap().into_float_value();
        let zero = ir.f64(0.0);
        let inf = ir.f64_bits(0x7ff0000000000000);
        let ax = ir.fabs_f64(x)?;
        let ay = ir.fabs_f64(y)?;
        let any_nan = ir.fcmp(FloatPredicate::UNO, x, y)?;
        let x_zero = ir.fcmp(FloatPredicate::OEQ, ax, zero)?;
        let y_zero = ir.fcmp(FloatPredicate::OEQ, ay, zero)?;
        let x_inf = ir.fcmp(FloatPredicate::OEQ, ax, inf)?;
        let y_inf = ir.fcmp(FloatPredicate::OEQ, ay, inf)?;
        let is_spec = ir.or(
            ir.or(any_nan, ir.or(x_zero, y_zero)?)?,
            ir.or(x_inf, y_inf)?,
        )?;
        ir.br_cond(is_spec, bb_spec, bb_norm)?;

        ir.pos(bb_spec);
        let pi = ir.f64_bits(0x400921fb54442d18);
        let pi2 = ir.f64_bits(0x3ff921fb54442d18);
        let pi4 = ir.f64_bits(0x3fe921fb54442d18);
        let pi34 = ir.f64_bits(0x4002d97c7f3321d2);
        let x_sign = ir.icmp(IntPredicate::SLT, ir.f64_to_i64(x)?, ir.i64(0))?;
        let r_y_zero = ir.sel_f(x_sign, ir.copysign_f64(pi, y)?, y)?;
        let r_x_zero = ir.copysign_f64(pi2, y)?;
        let r_both_inf = ir.copysign_f64(ir.sel_f(x_sign, pi34, pi4)?, y)?;
        let r_y_inf = ir.copysign_f64(pi2, y)?;
        let r_x_inf = ir.copysign_f64(ir.sel_f(x_sign, pi, zero)?, y)?;

        let s0 = ir.sel_f(y_inf, ir.sel_f(x_inf, r_both_inf, r_y_inf)?, r_x_inf)?;
        let s1 = ir.sel_f(x_zero, r_x_zero, s0)?;
        let s2 = ir.sel_f(y_zero, r_y_zero, s1)?;
        ir.ret(ir.sel_f(any_nan, ir.fadd(x, y)?, s2)?)?;

        ir.pos(bb_norm);
        let a = ir.call_fn_f(atan, &[ir.fdiv(ay, ax)?.into()])?;
        let x_neg = ir.fcmp(FloatPredicate::OLT, x, zero)?;
        let reflected = ir.fsub(
            ir.f64_bits(0x400921fb54442d18),
            ir.fsub(a, ir.f64_bits(0x3ca1a62633145c07))?,
        )?;
        let mag = ir.sel_f(x_neg, reflected, a)?;
        ir.ret(ir.copysign_f64(mag, y)?)?;
        Ok(f)
    }

    fn get_or_emit_asin_small_f64(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        if let Some(f) = self.asin_small_f64 {
            return Ok(f);
        }
        let f = self.add_internal_fn(
            "__agk_math_asin_small_f64",
            sig_fn_type(self.ctx, MathSig::F64Unary),
        );
        let ir = self.ir();
        ir.pos(self.ctx.append_basic_block(f, "entry"));
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let x2 = ir.fmul(x, x)?;
        let p = ir.horner_f64(
            x2,
            &[
                0x3f9d72b2bc8155f8,
                0xbf8e6aaa8a0a04cc,
                0x3f91d189408314ee,
                0x3f765a9c4dfcf8b2,
                0x3f852420b04b37be,
                0x3f8782651caa6547,
                0x3f8c9cf07674736a,
                0x3f91c4d35cf95421,
                0x3f96e8bb1c8209a2,
                0x3f9f1c71c1db0623,
                0x3fa6db6db6e31f13,
                0x3fb3333333332eca,
                0x3fc5555555555556,
            ],
        )?;
        let res = ir.fma_f64(ir.fmul(x, x2)?, p, x)?;
        ir.ret(res)?;
        self.asin_small_f64 = Some(f);
        Ok(f)
    }

    fn emit_asin(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let small = self.get_or_emit_asin_small_f64()?;
        let f = self.add_internal_fn("__agk_math_asin", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_ok = self.ctx.append_basic_block(f, "ok");
        let bb_lo = self.ctx.append_basic_block(f, "lo");
        let bb_hi = self.ctx.append_basic_block(f, "hi");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLE, ax, ir.f64(1.0))?,
            bb_ok,
            bb_bad,
        )?;

        ir.pos(bb_bad);
        ir.ret(ir.sel_f(
            ir.is_nan(x)?,
            ir.fadd(x, x)?,
            ir.f64_bits(0x7ff8000000000000),
        )?)?;

        ir.pos(bb_ok);
        ir.br_cond(ir.fcmp(FloatPredicate::OLE, ax, ir.f64(0.5))?, bb_lo, bb_hi)?;

        ir.pos(bb_lo);
        ir.ret(ir.call_fn_f(small, &[x.into()])?)?;

        ir.pos(bb_hi);
        let s = ir.sqrt_f64(ir.fmul(ir.f64(0.5), ir.fsub(ir.f64(1.0), ax)?)?)?;
        let t = ir.fmul(ir.f64(2.0), ir.call_fn_f(small, &[s.into()])?)?;
        let mag = ir.fsub(
            ir.f64_bits(0x3ff921fb54442d18),
            ir.fsub(t, ir.f64_bits(0x3c91a62633145c07))?,
        )?;
        ir.ret(ir.copysign_f64(mag, x)?)?;
        Ok(f)
    }

    fn emit_acos(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let small = self.get_or_emit_asin_small_f64()?;
        let f = self.add_internal_fn("__agk_math_acos", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_ok = self.ctx.append_basic_block(f, "ok");
        let bb_pos = self.ctx.append_basic_block(f, "pos");
        let bb_chk_neg = self.ctx.append_basic_block(f, "chk_neg");
        let bb_neg = self.ctx.append_basic_block(f, "neg");
        let bb_mid = self.ctx.append_basic_block(f, "mid");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLE, ax, ir.f64(1.0))?,
            bb_ok,
            bb_bad,
        )?;

        ir.pos(bb_bad);
        ir.ret(ir.sel_f(
            ir.is_nan(x)?,
            ir.fadd(x, x)?,
            ir.f64_bits(0x7ff8000000000000),
        )?)?;

        ir.pos(bb_ok);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OGT, x, ir.f64(0.5))?,
            bb_pos,
            bb_chk_neg,
        )?;

        ir.pos(bb_pos);
        let s = ir.sqrt_f64(ir.fmul(ir.f64(0.5), ir.fsub(ir.f64(1.0), x)?)?)?;
        ir.ret(ir.fmul(ir.f64(2.0), ir.call_fn_f(small, &[s.into()])?)?)?;

        ir.pos(bb_chk_neg);
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, x, ir.f64(-0.5))?,
            bb_neg,
            bb_mid,
        )?;

        ir.pos(bb_neg);
        let s = ir.sqrt_f64(ir.fmul(ir.f64(0.5), ir.fadd(ir.f64(1.0), x)?)?)?;
        let t = ir.fmul(ir.f64(2.0), ir.call_fn_f(small, &[s.into()])?)?;
        ir.ret(ir.fsub(
            ir.f64_bits(0x400921fb54442d18),
            ir.fsub(t, ir.f64_bits(0x3ca1a62633145c07))?,
        )?)?;

        ir.pos(bb_mid);
        let t = ir.call_fn_f(small, &[x.into()])?;
        ir.ret(ir.fsub(
            ir.f64_bits(0x3ff921fb54442d18),
            ir.fsub(t, ir.f64_bits(0x3c91a62633145c07))?,
        )?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // Full-range f32 trig: sinf, cosf, tanf (Cody-Waite + 192-bit Payne-Hanek)
    // -------------------------------------------------------------------------

    /// Emits `{ i32 quadrant, float reduced } __agk_math_trig_reduce_f32(float ax)`
    /// for finite `ax >= 0.0`. Fast 4-part FP32 Cody-Waite for `ax <= 8192.0`,
    /// exact branchless 192-bit Payne-Hanek for `ax > 8192.0` up to `FLT_MAX`.
    fn get_or_emit_trig_reduce_f32(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        if let Some(f) = self.trig_reduce_f32 {
            return Ok(f);
        }
        let ret_ty = self.ctx.struct_type(
            &[self.ctx.i32_type().into(), self.ctx.f32_type().into()],
            false,
        );
        let fn_ty = ret_ty.fn_type(&[self.ctx.f32_type().into()], false);
        let f = self.add_internal_fn("__agk_math_trig_reduce_f32", fn_ty);
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_fast = self.ctx.append_basic_block(f, "fast");
        let bb_ph = self.ctx.append_basic_block(f, "payne_hanek");

        ir.pos(entry);
        let ax = f.get_nth_param(0).unwrap().into_float_value();
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLE, ax, ir.f32(8192.0))?,
            bb_fast,
            bb_ph,
        )?;

        // Fast path: 4-part exact FP32 Cody-Waite (11+11+11+24 = 57 bits of pi/2).
        ir.pos(bb_fast);
        let k = ir.rint_f32(ir.fmul(ax, ir.f32_bits(0x3f22f983))?)?;
        let nk = ir.fneg(k)?;
        let r1 = ir.fma_f32(nk, ir.f32_bits(0x3fc90000), ax)?;
        let r2 = ir.fma_f32(nk, ir.f32_bits(0x39fda000), r1)?;
        let r3 = ir.fma_f32(nk, ir.f32_bits(0x33a22000), r2)?;
        let r = ir.fma_f32(nk, ir.f32_bits(0x2c34611a), r3)?;
        let q = ir.and(ir.fptosi_i32(k)?, ir.i32(3))?;
        let mut pack = ret_ty.get_undef();
        pack =
            ir.b.build_insert_value(pack, q, 0, "")
                .map_err(ir_err)?
                .into_struct_value();
        pack =
            ir.b.build_insert_value(pack, r, 1, "")
                .map_err(ir_err)?
                .into_struct_value();
        ir.ret(pack)?;

        // Slow path: exact 256-bit Payne-Hanek for ax in (8192.0, FLT_MAX].
        ir.pos(bb_ph);
        let bits = ir.f32_to_i32(ax)?;
        let e = ir.sub(ir.lshr(bits, ir.i32(23))?, ir.i32(127))?;
        let m32 = ir.or(ir.and(bits, ir.i32(0x7fffff))?, ir.i32(0x800000))?;
        let j = ir.add(e, ir.i32(39))?;
        let idx = ir.lshr(j, ir.i32(6))?;
        let sh = ir.zext_i64(ir.and(j, ir.i32(63))?)?;

        let w_zero = ir.i64(0);
        let w0 = ir.i64(0xa2f9836e4e441529u64 as i64);
        let w1 = ir.i64(0xfc2757d1f534ddc0u64 as i64);
        let w2 = ir.i64(0xdb6295993c439041u64 as i64);
        let w3 = ir.i64(0xfe5163abdebbc561u64 as i64);
        let is_idx0 = ir.icmp(IntPredicate::EQ, idx, ir.i32(0))?;
        let is_idx1 = ir.icmp(IntPredicate::EQ, idx, ir.i32(1))?;
        let a0 = ir.sel_i(is_idx0, w_zero, ir.sel_i(is_idx1, w0, w1)?)?;
        let a1 = ir.sel_i(is_idx0, w0, ir.sel_i(is_idx1, w1, w2)?)?;
        let a2 = ir.sel_i(is_idx0, w1, ir.sel_i(is_idx1, w2, w3)?)?;

        let hi_word = ir.fshl_i64(a0, a1, sh)?;
        let lo_word = ir.fshl_i64(a1, a2, sh)?;
        let m64 = ir.zext_i64(m32)?;
        let m128 = ir.zext_i128(m64)?;
        let lo128 = ir.zext_i128(lo_word)?;
        let carry = ir.trunc_i64(ir.lshr(ir.mul(m128, lo128)?, ir.i128(64))?)?;
        let prod = ir.add(ir.mul(m64, hi_word)?, carry)?;
        let q64 = ir.and(
            ir.lshr(ir.add(prod, ir.i64(1i64 << 61))?, ir.i64(62))?,
            ir.i64(3),
        )?;
        let q_ph = ir.trunc_i32(q64)?;
        let s64 = ir.shl(prod, ir.i64(2))?;
        // PI/2 * 2^-64 = 8.515269926528379e-20
        let r64 = ir.fmul(ir.sitofp_f64(s64)?, ir.f64_bits(0x3bf921fb54442d18))?;
        let r_ph = ir.fptrunc_f32(r64)?;

        let mut pack_ph = ret_ty.get_undef();
        pack_ph =
            ir.b.build_insert_value(pack_ph, q_ph, 0, "")
                .map_err(ir_err)?
                .into_struct_value();
        pack_ph =
            ir.b.build_insert_value(pack_ph, r_ph, 1, "")
                .map_err(ir_err)?
                .into_struct_value();
        ir.ret(pack_ph)?;

        self.trig_reduce_f32 = Some(f);
        Ok(f)
    }

    fn emit_sincosf(&mut self, is_cos: bool) -> CodegenResult<FunctionValue<'nv>> {
        let reduce = self.get_or_emit_trig_reduce_f32()?;
        let name = if is_cos {
            "__agk_math_cosf"
        } else {
            "__agk_math_sinf"
        };
        let f = self.add_internal_fn(name, sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_ok = self.ctx.append_basic_block(f, "ok");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        let finite = ir.fcmp(FloatPredicate::OLT, ax, ir.f32_bits(0x7f800000))?;
        ir.br_cond(finite, bb_ok, bb_bad)?;

        ir.pos(bb_bad);
        ir.ret(ir.fsub(x, x)?)?;

        ir.pos(bb_ok);
        let reduced =
            ir.b.build_call(reduce, &[ax.into()], "")
                .map_err(ir_err)?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::new("trig_reduce returned void"))?
                .into_struct_value();
        let q0 =
            ir.b.build_extract_value(reduced, 0, "q")
                .map_err(ir_err)?
                .into_int_value();
        let r =
            ir.b.build_extract_value(reduced, 1, "r")
                .map_err(ir_err)?
                .into_float_value();
        // cos(ax) = sin(ax + pi/2), i.e. quadrant + 1.
        let q = if is_cos { ir.add(q0, ir.i32(1))? } else { q0 };
        let r2 = ir.fmul(r, r)?;
        let sin_p = ir.fma_f32(
            ir.fmul(r, r2)?,
            ir.horner_f32(r2, &[0x3638ef1d, 0xb9500d01, 0x3c088889, 0xbe2aaaab])?,
            r,
        )?;
        let cos_tail = ir.horner_f32(r2, &[0xb493f27e, 0x37d00d01, 0xbab60b61, 0x3d2aaaab])?;
        let cos_p = ir.fma_f32(
            ir.fmul(r2, r2)?,
            cos_tail,
            ir.fma_f32(ir.f32(-0.5), r2, ir.f32(1.0))?,
        )?;

        let use_cos = ir.icmp(IntPredicate::NE, ir.and(q, ir.i32(1))?, ir.i32(0))?;
        let val0 = ir.sel_f(use_cos, cos_p, sin_p)?;
        let flip_q = ir.icmp(IntPredicate::NE, ir.and(q, ir.i32(2))?, ir.i32(0))?;
        let val1 = ir.sel_f(flip_q, ir.fneg(val0)?, val0)?;
        if is_cos {
            ir.ret(val1)?;
        } else {
            // Preserve sinf(-0.0) == -0.0 and odd symmetry sinf(-x) == -sinf(x).
            let x_neg = ir.icmp(IntPredicate::SLT, ir.f32_to_i32(x)?, ir.i32(0))?;
            let is_zero = ir.fcmp(FloatPredicate::OEQ, ax, ir.f32(0.0))?;
            let val2 = ir.sel_f(x_neg, ir.fneg(val1)?, val1)?;
            ir.ret(ir.sel_f(is_zero, x, val2)?)?;
        }
        Ok(f)
    }

    fn emit_tanf(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let reduce = self.get_or_emit_trig_reduce_f32()?;
        let f = self.add_internal_fn("__agk_math_tanf", sig_fn_type(self.ctx, MathSig::F32Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_ok = self.ctx.append_basic_block(f, "ok");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f32(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f32_bits(0x7f800000))?,
            bb_ok,
            bb_bad,
        )?;

        ir.pos(bb_bad);
        ir.ret(ir.fsub(x, x)?)?;

        ir.pos(bb_ok);
        let reduced =
            ir.b.build_call(reduce, &[ax.into()], "")
                .map_err(ir_err)?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::new("trig_reduce returned void"))?
                .into_struct_value();
        let q =
            ir.b.build_extract_value(reduced, 0, "q")
                .map_err(ir_err)?
                .into_int_value();
        let r =
            ir.b.build_extract_value(reduced, 1, "r")
                .map_err(ir_err)?
                .into_float_value();
        let r2 = ir.fmul(r, r)?;
        let tp = ir.horner_f32(
            r2,
            &[
                0x3b7bdd30, 0x3a9b5ccb, 0x3c233846, 0x3cb11eca, 0x3d5d294d, 0x3e088844, 0x3eaaaaab,
            ],
        )?;
        let tan_r = ir.fma_f32(ir.fmul(r, r2)?, tp, r)?;
        let is_odd_q = ir.icmp(IntPredicate::NE, ir.and(q, ir.i32(1))?, ir.i32(0))?;
        let val0 = ir.sel_f(is_odd_q, ir.fdiv(ir.f32(-1.0), tan_r)?, tan_r)?;
        let x_neg = ir.icmp(IntPredicate::SLT, ir.f32_to_i32(x)?, ir.i32(0))?;
        let is_zero = ir.fcmp(FloatPredicate::OEQ, ax, ir.f32(0.0))?;
        let val1 = ir.sel_f(x_neg, ir.fneg(val0)?, val0)?;
        ir.ret(ir.sel_f(is_zero, x, val1)?)?;
        Ok(f)
    }

    // -------------------------------------------------------------------------
    // Full-range f64 trig: sin, cos, tan (4-part Cody-Waite + 256-bit Payne-Hanek)
    // -------------------------------------------------------------------------

    /// Emits `{ i32 quadrant, double r_hi, double r_lo } __agk_math_trig_reduce_f64(double ax)`
    /// for finite `ax >= 0.0`.
    /// - Fast path (`ax <= 2^20`): 4-part exact Cody-Waite (33+33+33+53 = 152 bits
    ///   of `pi/2`, so every `k * C_i` for `|k| < 2^20` is exact in FP64).
    /// - Large path (`ax > 2^20` up to `DBL_MAX`): exact Payne-Hanek multiplying
    ///   the 53-bit significand by 256 aligned bits of `2/pi` to retain 190
    ///   fractional bits (> 125 accurate bits even under the 61-bit worst-case
    ///   Kahan/Ng cancellation for IEEE-754 `f64`).
    fn get_or_emit_trig_reduce_f64(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        if let Some(f) = self.trig_reduce_f64 {
            return Ok(f);
        }
        let ret_ty = self.ctx.struct_type(
            &[
                self.ctx.i32_type().into(),
                self.ctx.f64_type().into(),
                self.ctx.f64_type().into(),
            ],
            false,
        );
        let fn_ty = ret_ty.fn_type(&[self.ctx.f64_type().into()], false);
        let f = self.add_internal_fn("__agk_math_trig_reduce_f64", fn_ty);
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_fast = self.ctx.append_basic_block(f, "fast");
        let bb_ph = self.ctx.append_basic_block(f, "payne_hanek");

        ir.pos(entry);
        let ax = f.get_nth_param(0).unwrap().into_float_value();
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLE, ax, ir.f64(1048576.0))?,
            bb_fast,
            bb_ph,
        )?;

        // Fast path: 4-part exact Cody-Waite (152 bits of pi/2) with compensated remainder.
        ir.pos(bb_fast);
        let k = ir.rint_f64(ir.fmul(ax, ir.f64_bits(0x3fe45f306dc9c883))?)?;
        let nk = ir.fneg(k)?;
        let r1 = ir.fma_f64(nk, ir.f64_bits(0x3ff921fb54400000), ax)?;
        let w2 = ir.fmul(nk, ir.f64_bits(0x3dd0b4611a600000))?;
        let (r2, e2) = two_sum_f64(&ir, r1, w2)?;
        let w3 = ir.fmul(nk, ir.f64_bits(0x3ba3198a2e000000))?;
        let (r3, e3) = two_sum_f64(&ir, r2, w3)?;
        let t4 = ir.fma_f64(nk, ir.f64_bits(0x397b839a252049c1), ir.fadd(e2, e3)?)?;
        let (r_hi_fast, r_lo_fast) = two_sum_f64(&ir, r3, t4)?;
        let q_fast = ir.and(ir.fptosi_i32(k)?, ir.i32(3))?;

        let mut pack_fast = ret_ty.get_undef();
        pack_fast =
            ir.b.build_insert_value(pack_fast, q_fast, 0, "")
                .map_err(ir_err)?
                .into_struct_value();
        pack_fast =
            ir.b.build_insert_value(pack_fast, r_hi_fast, 1, "")
                .map_err(ir_err)?
                .into_struct_value();
        pack_fast =
            ir.b.build_insert_value(pack_fast, r_lo_fast, 2, "")
                .map_err(ir_err)?
                .into_struct_value();
        ir.ret(pack_fast)?;

        // Slow path: exact Payne-Hanek for ax in (2^20, DBL_MAX].
        // Table P[0..21]: P[0] = 0 (integer bits of 2/pi), P[1..=20] = first 1280 bits of 2/pi.
        ir.pos(bb_ph);
        const TWO_OVER_PI_WORDS: [u64; 21] = [
            0x0000000000000000,
            0xa2f9836e4e441529,
            0xfc2757d1f534ddc0,
            0xdb6295993c439041,
            0xfe5163abdebbc561,
            0xb7246e3a424dd2e0,
            0x06492eea09d1921c,
            0xfe1deb1cb129a73e,
            0xe88235f52ebb4484,
            0xe99c7026b45f7e41,
            0x3991d639835339f4,
            0x9c845f8bbdf9283b,
            0x1ff897ffde05980f,
            0xef2f118b5a0a6d1f,
            0x6d367ecf27cb09b7,
            0x4f463f669e5fea2d,
            0x7527bac7ebe5f17b,
            0x3d0739f78a5292ea,
            0x6bfb5fb11f8d5d08,
            0x56033046fc7b6bab,
            0xf0cfbc209af4361d,
        ];
        let i64_ty = self.ctx.i64_type();
        let arr_ty = i64_ty.array_type(TWO_OVER_PI_WORDS.len() as u32);
        let init_vals: Vec<_> = TWO_OVER_PI_WORDS
            .iter()
            .map(|&w| i64_ty.const_int(w, false))
            .collect();
        let table_name = self.unique_global_name("__agk_math_two_over_pi_f64");
        let table = self.module.add_global(arr_ty, None, &table_name);
        table.set_linkage(Linkage::Internal);
        table.set_constant(true);
        table.set_initializer(&i64_ty.const_array(&init_vals));

        let bits = ir.f64_to_i64(ax)?;
        let e = ir.sub(ir.lshr(bits, ir.i64(52))?, ir.i64(1023))?;
        let m = ir.or(
            ir.and(bits, ir.i64(0x000fffffffffffff))?,
            ir.i64(0x0010000000000000),
        )?;
        // j = e + 10 lies in [30, 1033] -> idx in [0, 16], idx + 4 <= 20.
        // All bits before offset j have weight >= 2^2 = 4 after multiplying by m * 2^(e - 52).
        let j = ir.add(e, ir.i64(10))?;
        let idx = ir.lshr(j, ir.i64(6))?;
        let sh = ir.and(j, ir.i64(63))?;

        let mut words = Vec::with_capacity(5);
        for off in 0..5i64 {
            let elem_idx = ir.add(idx, ir.i64(off))?;
            let ptr = unsafe {
                ir.b.build_in_bounds_gep(
                    arr_ty,
                    table.as_pointer_value(),
                    &[ir.i64(0), elem_idx],
                    "",
                )
            }
            .map_err(ir_err)?;
            let val =
                ir.b.build_load(i64_ty, ptr, "")
                    .map_err(ir_err)?
                    .into_int_value();
            words.push(val);
        }

        let h0 = ir.fshl_i64(words[0], words[1], sh)?;
        let h1 = ir.fshl_i64(words[1], words[2], sh)?;
        let h2 = ir.fshl_i64(words[2], words[3], sh)?;
        let h3 = ir.fshl_i64(words[3], words[4], sh)?;

        // Multiply 53-bit m by 256-bit (h0, h1, h2, h3), retaining top 192 bits (p0, p1, p2)
        // mod 4 at weight 2^-190 (top 2 bits of p0 are quadrant mod 4, next 190 bits are fraction).
        let m128 = ir.zext_i128(m)?;
        let t3 = ir.mul(m128, ir.zext_i128(h3)?)?;
        let c3 = ir.lshr(t3, ir.i128(64))?;
        let t2 = ir.add(ir.mul(m128, ir.zext_i128(h2)?)?, c3)?;
        let p2 = ir.trunc_i64(t2)?;
        let c2 = ir.lshr(t2, ir.i128(64))?;
        let t1 = ir.add(ir.mul(m128, ir.zext_i128(h1)?)?, c2)?;
        let p1 = ir.trunc_i64(t1)?;
        let c1 = ir.trunc_i64(ir.lshr(t1, ir.i128(64))?)?;
        let p0 = ir.add(ir.mul(m, h0)?, c1)?;

        // Round to nearest quadrant: bit 61 of p0 is the 0.5 bit.
        let q64 = ir.and(
            ir.lshr(ir.add(p0, ir.i64(1i64 << 61))?, ir.i64(62))?,
            ir.i64(3),
        )?;
        let q_ph = ir.trunc_i32(q64)?;

        // Shift left by 2 so (s0, s1, s2) is the signed 192-bit two's-complement fraction * 2^192.
        let s0 = ir.fshl_i64(p0, p1, ir.i64(2))?;
        let s1 = ir.fshl_i64(p1, p2, ir.i64(2))?;
        let s2 = ir.shl(p2, ir.i64(2))?;

        let neg = ir.icmp(IntPredicate::SLT, s0, ir.i64(0))?;
        let zero64 = ir.i64(0);
        let b2 = ir.zext_i64(ir.icmp(IntPredicate::NE, s2, zero64)?)?;
        let b1 = ir.zext_i64(ir.icmp(IntPredicate::NE, ir.or(s1, s2)?, zero64)?)?;
        let nm2 = ir.sub(zero64, s2)?;
        let nm1 = ir.sub(ir.sub(zero64, s1)?, b2)?;
        let nm0 = ir.sub(ir.sub(zero64, s0)?, b1)?;
        let m0_a = ir.sel_i(neg, nm0, s0)?;
        let m1_a = ir.sel_i(neg, nm1, s1)?;
        let m2_a = ir.sel_i(neg, nm2, s2)?;

        // Normalize up to 127 leading zeros (f64 worst case is 61 bits).
        let m0_zero = ir.icmp(IntPredicate::EQ, m0_a, zero64)?;
        let m0 = ir.sel_i(m0_zero, m1_a, m0_a)?;
        let m1 = ir.sel_i(m0_zero, m2_a, m1_a)?;
        let m2 = ir.sel_i(m0_zero, zero64, m2_a)?;
        let base_lz = ir.sel_i(m0_zero, ir.i64(64), zero64)?;
        let lz = ir.ctlz_i64(m0)?;
        let tot_lz = ir.trunc_i32(ir.add(base_lz, lz)?)?;
        let n0 = ir.fshl_i64(m0, m1, lz)?;
        let n1 = ir.fshl_i64(m1, m2, lz)?;

        // Extract top 106 bits of (n0, n1) as two exact 53-bit doubles, scale, and multiply by pi/2.
        let hi53 = ir.lshr(n0, ir.i64(11))?;
        let lo53 = ir.or(
            ir.shl(ir.and(n0, ir.i64(0x7ff))?, ir.i64(42))?,
            ir.lshr(n1, ir.i64(22))?,
        )?;
        let exp_hi = ir.sub(ir.i32(-53), tot_lz)?;
        let exp_lo = ir.sub(ir.i32(-106), tot_lz)?;
        let f_hi_pos = ir.ldexp_f64(ir.sitofp_f64(hi53)?, exp_hi)?;
        let f_lo_pos = ir.ldexp_f64(ir.sitofp_f64(lo53)?, exp_lo)?;
        let f_hi = ir.sel_f(neg, ir.fneg(f_hi_pos)?, f_hi_pos)?;
        let f_lo = ir.sel_f(neg, ir.fneg(f_lo_pos)?, f_lo_pos)?;

        let pi2_hi = ir.f64_bits(0x3ff921fb54442d18);
        let pi2_lo = ir.f64_bits(0x3c91a62633145c07);
        let r_hi0 = ir.fmul(f_hi, pi2_hi)?;
        let r_err = ir.fma_f64(f_hi, pi2_hi, ir.fneg(r_hi0)?)?;
        let r_lo0 = ir.fma_f64(f_hi, pi2_lo, ir.fma_f64(f_lo, pi2_hi, r_err)?)?;
        let (r_hi_ph, r_lo_ph) = fast_two_sum_f64(&ir, r_hi0, r_lo0)?;

        let mut pack_ph = ret_ty.get_undef();
        pack_ph =
            ir.b.build_insert_value(pack_ph, q_ph, 0, "")
                .map_err(ir_err)?
                .into_struct_value();
        pack_ph =
            ir.b.build_insert_value(pack_ph, r_hi_ph, 1, "")
                .map_err(ir_err)?
                .into_struct_value();
        pack_ph =
            ir.b.build_insert_value(pack_ph, r_lo_ph, 2, "")
                .map_err(ir_err)?
                .into_struct_value();
        ir.ret(pack_ph)?;

        self.trig_reduce_f64 = Some(f);
        Ok(f)
    }

    fn emit_sincos(&mut self, is_cos: bool) -> CodegenResult<FunctionValue<'nv>> {
        let reduce = self.get_or_emit_trig_reduce_f64()?;
        let name = if is_cos {
            "__agk_math_cos"
        } else {
            "__agk_math_sin"
        };
        let f = self.add_internal_fn(name, sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_ok = self.ctx.append_basic_block(f, "ok");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        let finite = ir.fcmp(FloatPredicate::OLT, ax, ir.f64_bits(0x7ff0000000000000))?;
        ir.br_cond(finite, bb_ok, bb_bad)?;

        ir.pos(bb_bad);
        ir.ret(ir.fsub(x, x)?)?;

        ir.pos(bb_ok);
        let reduced =
            ir.b.build_call(reduce, &[ax.into()], "")
                .map_err(ir_err)?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::new("trig_reduce_f64 returned void"))?
                .into_struct_value();
        let q0 =
            ir.b.build_extract_value(reduced, 0, "q")
                .map_err(ir_err)?
                .into_int_value();
        let r_hi =
            ir.b.build_extract_value(reduced, 1, "r_hi")
                .map_err(ir_err)?
                .into_float_value();
        let r_lo =
            ir.b.build_extract_value(reduced, 2, "r_lo")
                .map_err(ir_err)?
                .into_float_value();
        // cos(ax) = sin(ax + pi/2), i.e. quadrant + 1.
        let q = if is_cos { ir.add(q0, ir.i32(1))? } else { q0 };
        let (s_hi, s_lo) = emit_sin_kernel_dd_f64(&ir, r_hi, r_lo)?;
        let (c_hi, c_lo) = emit_cos_kernel_dd_f64(&ir, r_hi, r_lo)?;
        let sin_v = ir.fadd(s_hi, s_lo)?;
        let cos_v = ir.fadd(c_hi, c_lo)?;

        let use_cos = ir.icmp(IntPredicate::NE, ir.and(q, ir.i32(1))?, ir.i32(0))?;
        let val0 = ir.sel_f(use_cos, cos_v, sin_v)?;
        let flip_q = ir.icmp(IntPredicate::NE, ir.and(q, ir.i32(2))?, ir.i32(0))?;
        let val1 = ir.sel_f(flip_q, ir.fneg(val0)?, val0)?;
        if is_cos {
            ir.ret(val1)?;
        } else {
            // Preserve sin(-0.0) == -0.0 and odd symmetry sin(-x) == -sin(x).
            let x_neg = ir.icmp(IntPredicate::SLT, ir.f64_to_i64(x)?, ir.i64(0))?;
            let is_zero = ir.fcmp(FloatPredicate::OEQ, ax, ir.f64(0.0))?;
            let val2 = ir.sel_f(x_neg, ir.fneg(val1)?, val1)?;
            ir.ret(ir.sel_f(is_zero, x, val2)?)?;
        }
        Ok(f)
    }

    fn emit_tan(&mut self) -> CodegenResult<FunctionValue<'nv>> {
        let reduce = self.get_or_emit_trig_reduce_f64()?;
        let f = self.add_internal_fn("__agk_math_tan", sig_fn_type(self.ctx, MathSig::F64Unary));
        let ir = self.ir();
        let entry = self.ctx.append_basic_block(f, "entry");
        let bb_bad = self.ctx.append_basic_block(f, "bad");
        let bb_ok = self.ctx.append_basic_block(f, "ok");

        ir.pos(entry);
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let ax = ir.fabs_f64(x)?;
        ir.br_cond(
            ir.fcmp(FloatPredicate::OLT, ax, ir.f64_bits(0x7ff0000000000000))?,
            bb_ok,
            bb_bad,
        )?;

        ir.pos(bb_bad);
        ir.ret(ir.fsub(x, x)?)?;

        ir.pos(bb_ok);
        let reduced =
            ir.b.build_call(reduce, &[ax.into()], "")
                .map_err(ir_err)?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::new("trig_reduce_f64 returned void"))?
                .into_struct_value();
        let q =
            ir.b.build_extract_value(reduced, 0, "q")
                .map_err(ir_err)?
                .into_int_value();
        let r_hi =
            ir.b.build_extract_value(reduced, 1, "r_hi")
                .map_err(ir_err)?
                .into_float_value();
        let r_lo =
            ir.b.build_extract_value(reduced, 2, "r_lo")
                .map_err(ir_err)?
                .into_float_value();

        let (s_hi, s_lo) = emit_sin_kernel_dd_f64(&ir, r_hi, r_lo)?;
        let (c_hi, c_lo) = emit_cos_kernel_dd_f64(&ir, r_hi, r_lo)?;
        // Even quadrant: tan(r) = S / C; odd quadrant: -cot(r) = -C / S.
        // Selecting numerator and denominator before dividing avoids 0/0 at x == 0.
        let is_odd_q = ir.icmp(IntPredicate::NE, ir.and(q, ir.i32(1))?, ir.i32(0))?;
        let num_hi = ir.sel_f(is_odd_q, ir.fneg(c_hi)?, s_hi)?;
        let num_lo = ir.sel_f(is_odd_q, ir.fneg(c_lo)?, s_lo)?;
        let den_hi = ir.sel_f(is_odd_q, s_hi, c_hi)?;
        let den_lo = ir.sel_f(is_odd_q, s_lo, c_lo)?;

        let quo = ir.fdiv(num_hi, den_hi)?;
        let nq = ir.fneg(quo)?;
        let rem = ir.fadd(
            ir.fma_f64(nq, den_hi, num_hi)?,
            ir.fma_f64(nq, den_lo, num_lo)?,
        )?;
        let val0 = ir.fadd(quo, ir.fdiv(rem, den_hi)?)?;
        let x_neg = ir.icmp(IntPredicate::SLT, ir.f64_to_i64(x)?, ir.i64(0))?;
        let is_zero = ir.fcmp(FloatPredicate::OEQ, ax, ir.f64(0.0))?;
        let val1 = ir.sel_f(x_neg, ir.fneg(val0)?, val0)?;
        ir.ret(ir.sel_f(is_zero, x, val1)?)?;
        Ok(f)
    }
}

// -----------------------------------------------------------------------------
// Shared polynomial / decomposition building blocks
// -----------------------------------------------------------------------------

#[derive(Clone, Copy)]
enum LogBase {
    E,
    Two,
    Ten,
}

fn emit_exp2_poly_f32<'nv>(ir: &Ir<'nv, '_>, r: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
    // 2^r on [-0.5, 0.5], degree-7 Taylor (truncation error < 5.2e-9 < 0.05 ULP).
    let p = ir.horner_f32(
        r,
        &[
            0x377fe5fe, // (ln 2)^7 / 7!
            0x39218489, // (ln 2)^6 / 6!
            0x3aaec3ff, // (ln 2)^5 / 5!
            0x3c1d955b, // (ln 2)^4 / 4!
            0x3d635847, // (ln 2)^3 / 3!
            0x3e75fdf0, // (ln 2)^2 / 2!
            0x3f317218, // ln 2
        ],
    )?;
    ir.fma_f32(r, p, ir.f32(1.0))
}

fn emit_expm1_poly_f32<'nv>(
    ir: &Ir<'nv, '_>,
    r: FloatValue<'nv>,
) -> CodegenResult<FloatValue<'nv>> {
    // e^r - 1 on [-ln(2)/2, ln(2)/2], degree-7 Taylor (error < 5.1e-9).
    let p = ir.horner_f32(
        r,
        &[
            0x39500d01, // 1/7!
            0x3ab60b61, // 1/6!
            0x3c088889, // 1/5!
            0x3d2aaaab, // 1/4!
            0x3e2aaaab, // 1/3!
            0x3f000000, // 1/2!
        ],
    )?;
    ir.fma_f32(ir.fmul(r, r)?, p, r)
}

fn emit_exp2_poly_f64<'nv>(ir: &Ir<'nv, '_>, r: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
    // 2^r on [-0.5, 0.5], degree-13 Taylor (truncation error < 4.2e-18 < 0.04 ULP).
    let p = ir.horner_f64(
        r,
        &[
            0x3d7816193166d0f9,
            0x3dbc3bd650fc2986,
            0x3dfe8cac7351bb25,
            0x3e3e4cf5158b8eca,
            0x3e7b5253d395e7c4,
            0x3eb62c0223a5c824,
            0x3eeffcbfc588b0c7,
            0x3f2430912f86c787,
            0x3f55d87fe78a6731,
            0x3f83b2ab6fba4e77,
            0x3fac6b08d704a0c0,
            0x3fcebfbdff82c58f,
            0x3fe62e42fefa39ef,
        ],
    )?;
    ir.fma_f64(r, p, ir.f64(1.0))
}

fn emit_expm1_poly_f64<'nv>(
    ir: &Ir<'nv, '_>,
    r: FloatValue<'nv>,
) -> CodegenResult<FloatValue<'nv>> {
    // e^r - 1 on [-ln(2)/2, ln(2)/2], degree-13 Taylor (error < 3.9e-18).
    let p = ir.horner_f64(
        r,
        &[
            0x3de6124613a86d09,
            0x3e21eed8eff8d898,
            0x3e5ae64567f544e4,
            0x3e927e4fb7789f5c,
            0x3ec71de3a556c734,
            0x3efa01a01a01a01a,
            0x3f2a01a01a01a01a,
            0x3f56c16c16c16c17,
            0x3f81111111111111,
            0x3fa5555555555555,
            0x3fc5555555555555,
            0x3fe0000000000000,
        ],
    )?;
    ir.fma_f64(ir.fmul(r, r)?, p, r)
}

/// ln(1+f) = 2 atanh(f/(2+f)). Keep the division residual and the low
/// terms of the series: pow multiplies their error by the exponent.
fn emit_ln1p_hilo<'nv>(
    ir: &Ir<'nv, '_>,
    f: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>)> {
    let ty = f.get_type();
    let single = ty == ir.f32(0.0).get_type();
    let fma = |a, b, c| {
        if single {
            ir.fma_f32(a, b, c)
        } else {
            ir.fma_f64(a, b, c)
        }
    };
    let sum = |a, b| {
        if single {
            fast_two_sum_f32(ir, a, b)
        } else {
            fast_two_sum_f64(ir, a, b)
        }
    };
    let (den, den_lo) = sum(ty.const_float(2.0), f)?;
    // Double the numerator first so tiny log1p inputs don't round to zero.
    let num = ir.fadd(f, f)?;
    let q = ir.fdiv(num, den)?;
    let residual = fma(ir.fneg(q)?, den, num)?;
    let q_lo = ir.fdiv(fma(ir.fneg(q)?, den_lo, residual)?, den)?;
    let s = ir.fmul(q, ty.const_float(0.5))?;
    let z = ir.fmul(s, s)?;
    let z_lo = fma(s, q_lo, fma(s, s, ir.fneg(z)?)?)?;

    // z < 0.03. Each additional term gains about five bits. Compensate
    // the final Horner steps where rounding can still affect pow.
    let mut p = ty.const_zero();
    let mut low = ty.const_zero();
    let degree = if single { 7 } else { 14 };
    for i in (0..=degree).rev() {
        let d = (2 * i + 1) as f64;
        let c = if single {
            (1.0 / d) as f32 as f64
        } else {
            1.0 / d
        };
        let hi = ty.const_float(c);
        if i > 2 {
            p = fma(z, p, hi)?;
            continue;
        }
        let prod = ir.fmul(z, p)?;
        let prod_err = fma(z, p, ir.fneg(prod)?)?;
        let (next, err) = sum(hi, prod)?;
        let c_lo = ty.const_float((-c).mul_add(d, 1.0) / d);
        let correction = fma(z_lo, p, ir.fadd(c_lo, prod_err)?)?;
        low = fma(z, low, ir.fadd(correction, err)?)?;
        p = next;
    }
    let hi = ir.fmul(q, p)?;
    let err = fma(q, p, ir.fneg(hi)?)?;
    sum(hi, fma(q_lo, p, fma(q, low, err)?)?)
}

/// Decomposes finite `x > 0` into `(e_f, mh, ml)` where `x = 2^e * m`,
/// `m in [sqrt(1/2), sqrt(2)]`, and `ln(m) ≈ mh + ml` (~46 bits).
fn emit_log_decomp_f32<'nv>(
    ir: &Ir<'nv, '_>,
    x: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>, FloatValue<'nv>)> {
    let is_sub = ir.fcmp(FloatPredicate::OLT, x, ir.f32_bits(0x00800000))?;
    let x_n = ir.sel_f(is_sub, ir.fmul(x, ir.f32_bits(0x4b800000))?, x)?;
    let e_bias = ir.sel_i(is_sub, ir.i32(-24), ir.i32(0))?;
    let ix = ir.f32_to_i32(x_n)?;
    let adj = ir.add(ix, ir.i32(0x004afb0d))?;
    let e = ir.add(ir.sub(ir.lshr(adj, ir.i32(23))?, ir.i32(127))?, e_bias)?;
    let m_bits = ir.add(ir.and(adj, ir.i32(0x007fffff))?, ir.i32(0x3f3504f3))?;
    let m = ir.i32_to_f32(m_bits)?;
    let f = ir.fsub(m, ir.f32(1.0))?;
    let (mh, ml) = emit_ln1p_hilo(ir, f)?;
    Ok((ir.sitofp_f32(e)?, mh, ml))
}

fn emit_log2_combine_f32<'nv>(
    ir: &Ir<'nv, '_>,
    e_f: FloatValue<'nv>,
    mh: FloatValue<'nv>,
    ml: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>)> {
    let log2e_hi = ir.f32_bits(0x3fb8aa3b);
    let log2e_lo = ir.f32_bits(0x32a57060);
    let qhi = ir.fmul(mh, log2e_hi)?;
    let qerr = ir.fma_f32(mh, log2e_hi, ir.fneg(qhi)?)?;
    let qlo = ir.fadd(qerr, ir.fma_f32(mh, log2e_lo, ir.fmul(ml, log2e_hi)?)?)?;
    let (shi, slo) = two_sum_f32(ir, e_f, qhi)?;
    Ok((shi, ir.fadd(slo, qlo)?))
}

fn emit_log_decomp_f64<'nv>(
    ir: &Ir<'nv, '_>,
    x: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>, FloatValue<'nv>)> {
    let is_sub = ir.fcmp(FloatPredicate::OLT, x, ir.f64_bits(0x0010000000000000))?;
    let x_n = ir.sel_f(is_sub, ir.fmul(x, ir.f64_bits(0x4350000000000000))?, x)?;
    let e_bias = ir.sel_i(is_sub, ir.i64(-54), ir.i64(0))?;
    let ix = ir.f64_to_i64(x_n)?;
    let adj = ir.add(ix, ir.i64(0x00095f619980c433))?;
    let e = ir.add(ir.sub(ir.lshr(adj, ir.i64(52))?, ir.i64(1023))?, e_bias)?;
    let m_bits = ir.add(
        ir.and(adj, ir.i64(0x000fffffffffffff))?,
        ir.i64(0x3fe6a09e667f3bcd),
    )?;
    let m = ir.i64_to_f64(m_bits)?;
    let f = ir.fsub(m, ir.f64(1.0))?;
    let (mh, ml) = emit_ln1p_hilo(ir, f)?;
    Ok((ir.sitofp_f64(e)?, mh, ml))
}

fn emit_log2_combine_f64<'nv>(
    ir: &Ir<'nv, '_>,
    e_f: FloatValue<'nv>,
    mh: FloatValue<'nv>,
    ml: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>)> {
    let log2e_hi = ir.f64_bits(0x3ff71547652b82fe);
    let log2e_lo = ir.f64_bits(0x3c7777d0ffda0d24);
    let qhi = ir.fmul(mh, log2e_hi)?;
    let qerr = ir.fma_f64(mh, log2e_hi, ir.fneg(qhi)?)?;
    let qlo = ir.fadd(qerr, ir.fma_f64(mh, log2e_lo, ir.fmul(ml, log2e_hi)?)?)?;
    let (shi, slo) = two_sum_f64(ir, e_f, qhi)?;
    Ok((shi, ir.fadd(slo, qlo)?))
}

/// Computes `sin(x + y)` as a normalized double-double `(s_hi, s_lo)` for
/// `|x| <= pi/4`, `|y| <= 0.5 * ulp(x)` to > 65 bits of accuracy.
fn emit_sin_kernel_dd_f64<'nv>(
    ir: &Ir<'nv, '_>,
    x: FloatValue<'nv>,
    y: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>)> {
    let z = ir.fmul(x, x)?;
    let z_lo = ir.fma_f64(x, x, ir.fneg(z)?)?;
    let v = ir.fmul(x, z)?;
    let v_lo = ir.fadd(ir.fma_f64(x, z, ir.fneg(v)?)?, ir.fmul(x, z_lo)?)?;
    // Degree-17 odd Taylor tail S2..S8 (truncation error < 1e-20 on [-pi/4, pi/4]).
    let st = ir.horner_f64(
        z,
        &[
            0x3ce952c77030ad4a, //  1 / 17!
            0xbd6ae7f3e733b81f, // -1 / 15!
            0x3de6124613a86d09, //  1 / 13!
            0xbe5ae64567f544e4, // -1 / 11!
            0x3ec71de3a556c734, //  1 /  9!
            0xbf2a01a01a01a01a, // -1 /  7!
            0x3f81111111111111, //  1 /  5!
        ],
    )?;
    // -1/6 split into hi + lo for > 65-bit accuracy in the leading x^3 term.
    let s1_hi = ir.f64_bits(0xbfc5555555555555);
    let s1_lo = ir.f64_bits(0xbc65555555555555);
    let p1_hi = ir.fmul(v, s1_hi)?;
    let p1_lo = ir.fma_f64(v, s1_hi, ir.fneg(p1_hi)?)?;
    let t_poly = ir.fma_f64(
        ir.fmul(v, z)?,
        st,
        ir.fma_f64(v, s1_lo, ir.fma_f64(v_lo, s1_hi, p1_lo)?)?,
    )?;
    let t_all = ir.fadd(ir.fma_f64(ir.fmul(ir.f64(-0.5), z)?, y, t_poly)?, y)?;
    let (u_hi, u_lo) = fast_two_sum_f64(ir, x, p1_hi)?;
    fast_two_sum_f64(ir, u_hi, ir.fadd(u_lo, t_all)?)
}

/// Computes `cos(x + y)` as a normalized double-double `(c_hi, c_lo)` for
/// `|x| <= pi/4`, `|y| <= 0.5 * ulp(x)` to > 65 bits of accuracy.
fn emit_cos_kernel_dd_f64<'nv>(
    ir: &Ir<'nv, '_>,
    x: FloatValue<'nv>,
    y: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>)> {
    let z = ir.fmul(x, x)?;
    let z_lo = ir.fma_f64(x, x, ir.fneg(z)?)?;
    let hz = ir.fmul(ir.f64(0.5), z)?;
    let one = ir.f64(1.0);
    let w = ir.fsub(one, hz)?;
    let w_err = ir.fsub(ir.fsub(one, w)?, hz)?;
    let z2 = ir.fmul(z, z)?;
    let z2_lo = ir.fadd(
        ir.fma_f64(z, z, ir.fneg(z2)?)?,
        ir.fmul(ir.fmul(ir.f64(2.0), z)?, z_lo)?,
    )?;
    // Degree-16 even Taylor tail C2..C7 (truncation error < 2e-18 on [-pi/4, pi/4]).
    let ct = ir.horner_f64(
        z,
        &[
            0x3d2ae7f3e733b81f, //  1 / 16!
            0xbda93974a8c07c9d, // -1 / 14!
            0x3e21eed8eff8d898, //  1 / 12!
            0xbe927e4fb7789f5c, // -1 / 10!
            0x3efa01a01a01a01a, //  1 /  8!
            0xbf56c16c16c16c17, // -1 /  6!
        ],
    )?;
    // 1/24 split into hi + lo for > 65-bit accuracy in the leading x^4 term.
    let c1_hi = ir.f64_bits(0x3fa5555555555555);
    let c1_lo = ir.f64_bits(0x3c45555555555555);
    let k1_hi = ir.fmul(z2, c1_hi)?;
    let k1_lo = ir.fma_f64(z2, c1_hi, ir.fneg(k1_hi)?)?;
    let t_poly = ir.fma_f64(
        ir.fmul(z2, z)?,
        ct,
        ir.fma_f64(z2, c1_lo, ir.fma_f64(z2_lo, c1_hi, k1_lo)?)?,
    )?;
    let t_small = ir.fadd(
        ir.fma_f64(ir.f64(-0.5), z_lo, ir.fma_f64(ir.fneg(x)?, y, t_poly)?)?,
        w_err,
    )?;
    let (u_hi, u_lo) = fast_two_sum_f64(ir, w, k1_hi)?;
    fast_two_sum_f64(ir, u_hi, ir.fadd(u_lo, t_small)?)
}

fn fast_two_sum_f32<'nv>(
    ir: &Ir<'nv, '_>,
    a: FloatValue<'nv>,
    b: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>)> {
    let s = ir.fadd(a, b)?;
    let e = ir.fadd(ir.fsub(a, s)?, b)?;
    Ok((s, e))
}

fn two_sum_f32<'nv>(
    ir: &Ir<'nv, '_>,
    a: FloatValue<'nv>,
    b: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>)> {
    let s = ir.fadd(a, b)?;
    let v = ir.fsub(s, a)?;
    let e = ir.fadd(ir.fsub(a, ir.fsub(s, v)?)?, ir.fsub(b, v)?)?;
    Ok((s, e))
}

fn fast_two_sum_f64<'nv>(
    ir: &Ir<'nv, '_>,
    a: FloatValue<'nv>,
    b: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>)> {
    let s = ir.fadd(a, b)?;
    let e = ir.fadd(ir.fsub(a, s)?, b)?;
    Ok((s, e))
}

fn two_sum_f64<'nv>(
    ir: &Ir<'nv, '_>,
    a: FloatValue<'nv>,
    b: FloatValue<'nv>,
) -> CodegenResult<(FloatValue<'nv>, FloatValue<'nv>)> {
    let s = ir.fadd(a, b)?;
    let v = ir.fsub(s, a)?;
    let e = ir.fadd(ir.fsub(a, ir.fsub(s, v)?)?, ir.fsub(b, v)?)?;
    Ok((s, e))
}

// -----------------------------------------------------------------------------
// Compact inkwell IR builder helper
// -----------------------------------------------------------------------------

fn ir_err(e: inkwell::builder::BuilderError) -> CodegenError {
    CodegenError::new(format!("nvptx device math IR build failed: {e}"))
}

struct Ir<'nv, 'm> {
    ctx: &'nv Context,
    module: &'m Module<'nv>,
    b: Builder<'nv>,
}

impl<'nv, 'm> Ir<'nv, 'm> {
    fn pos(&self, bb: inkwell::basic_block::BasicBlock<'nv>) {
        self.b.position_at_end(bb);
    }

    fn f32(&self, v: f32) -> FloatValue<'nv> {
        self.ctx.f32_type().const_float(v as f64)
    }

    fn f32_bits(&self, bits: u32) -> FloatValue<'nv> {
        if (bits & 0x7f800000) == 0x7f800000 && (bits & 0x007fffff) != 0 {
            let i = self.ctx.i32_type().const_int(bits as u64, false);
            return self
                .b
                .build_bit_cast(i, self.ctx.f32_type(), "")
                .unwrap()
                .into_float_value();
        }
        self.ctx.f32_type().const_float(f32::from_bits(bits) as f64)
    }

    fn f64(&self, v: f64) -> FloatValue<'nv> {
        self.ctx.f64_type().const_float(v)
    }

    fn f64_bits(&self, bits: u64) -> FloatValue<'nv> {
        if (bits & 0x7ff0000000000000) == 0x7ff0000000000000 && (bits & 0x000fffffffffffff) != 0 {
            let i = self.ctx.i64_type().const_int(bits, false);
            return self
                .b
                .build_bit_cast(i, self.ctx.f64_type(), "")
                .unwrap()
                .into_float_value();
        }
        self.ctx.f64_type().const_float(f64::from_bits(bits))
    }

    fn i32(&self, v: i32) -> IntValue<'nv> {
        self.ctx.i32_type().const_int(v as u32 as u64, false)
    }

    fn i64(&self, v: i64) -> IntValue<'nv> {
        self.ctx.i64_type().const_int(v as u64, false)
    }

    fn i128(&self, v: u64) -> IntValue<'nv> {
        self.ctx.i128_type().const_int(v, false)
    }

    fn fadd(&self, a: FloatValue<'nv>, b: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.b.build_float_add(a, b, "").map_err(ir_err)
    }

    fn fsub(&self, a: FloatValue<'nv>, b: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.b.build_float_sub(a, b, "").map_err(ir_err)
    }

    fn fmul(&self, a: FloatValue<'nv>, b: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.b.build_float_mul(a, b, "").map_err(ir_err)
    }

    fn fdiv(&self, a: FloatValue<'nv>, b: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.b.build_float_div(a, b, "").map_err(ir_err)
    }

    fn fneg(&self, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.b.build_float_neg(a, "").map_err(ir_err)
    }

    fn add(&self, a: IntValue<'nv>, b: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b.build_int_add(a, b, "").map_err(ir_err)
    }

    fn sub(&self, a: IntValue<'nv>, b: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b.build_int_sub(a, b, "").map_err(ir_err)
    }

    fn mul(&self, a: IntValue<'nv>, b: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b.build_int_mul(a, b, "").map_err(ir_err)
    }

    fn udiv(&self, a: IntValue<'nv>, b: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b.build_int_unsigned_div(a, b, "").map_err(ir_err)
    }

    fn and(&self, a: IntValue<'nv>, b: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b.build_and(a, b, "").map_err(ir_err)
    }

    fn or(&self, a: IntValue<'nv>, b: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b.build_or(a, b, "").map_err(ir_err)
    }

    fn not(&self, a: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b.build_not(a, "").map_err(ir_err)
    }

    fn shl(&self, a: IntValue<'nv>, b: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b.build_left_shift(a, b, "").map_err(ir_err)
    }

    fn lshr(&self, a: IntValue<'nv>, b: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b.build_right_shift(a, b, false, "").map_err(ir_err)
    }

    fn fcmp(
        &self,
        pred: FloatPredicate,
        a: FloatValue<'nv>,
        b: FloatValue<'nv>,
    ) -> CodegenResult<IntValue<'nv>> {
        self.b.build_float_compare(pred, a, b, "").map_err(ir_err)
    }

    fn is_nan(&self, a: FloatValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.fcmp(FloatPredicate::UNO, a, a)
    }

    fn icmp(
        &self,
        pred: IntPredicate,
        a: IntValue<'nv>,
        b: IntValue<'nv>,
    ) -> CodegenResult<IntValue<'nv>> {
        self.b.build_int_compare(pred, a, b, "").map_err(ir_err)
    }

    fn sel_f(
        &self,
        cond: IntValue<'nv>,
        t: FloatValue<'nv>,
        f: FloatValue<'nv>,
    ) -> CodegenResult<FloatValue<'nv>> {
        Ok(self
            .b
            .build_select(cond, t, f, "")
            .map_err(ir_err)?
            .into_float_value())
    }

    fn sel_i(
        &self,
        cond: IntValue<'nv>,
        t: IntValue<'nv>,
        f: IntValue<'nv>,
    ) -> CodegenResult<IntValue<'nv>> {
        Ok(self
            .b
            .build_select(cond, t, f, "")
            .map_err(ir_err)?
            .into_int_value())
    }

    fn br_cond(
        &self,
        cond: IntValue<'nv>,
        t: inkwell::basic_block::BasicBlock<'nv>,
        f: inkwell::basic_block::BasicBlock<'nv>,
    ) -> CodegenResult<()> {
        self.b
            .build_conditional_branch(cond, t, f)
            .map_err(ir_err)?;
        Ok(())
    }

    fn ret(&self, v: impl BasicValue<'nv>) -> CodegenResult<()> {
        self.b.build_return(Some(&v)).map_err(ir_err)?;
        Ok(())
    }

    fn f32_to_i32(&self, v: FloatValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        Ok(self
            .b
            .build_bit_cast(v, self.ctx.i32_type(), "")
            .map_err(ir_err)?
            .into_int_value())
    }

    fn i32_to_f32(&self, v: IntValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        Ok(self
            .b
            .build_bit_cast(v, self.ctx.f32_type(), "")
            .map_err(ir_err)?
            .into_float_value())
    }

    fn f64_to_i64(&self, v: FloatValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        Ok(self
            .b
            .build_bit_cast(v, self.ctx.i64_type(), "")
            .map_err(ir_err)?
            .into_int_value())
    }

    fn i64_to_f64(&self, v: IntValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        Ok(self
            .b
            .build_bit_cast(v, self.ctx.f64_type(), "")
            .map_err(ir_err)?
            .into_float_value())
    }

    fn sitofp_f32(&self, v: IntValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.b
            .build_signed_int_to_float(v, self.ctx.f32_type(), "")
            .map_err(ir_err)
    }

    fn sitofp_f64(&self, v: IntValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.b
            .build_signed_int_to_float(v, self.ctx.f64_type(), "")
            .map_err(ir_err)
    }

    fn fptosi_i32(&self, v: FloatValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b
            .build_float_to_signed_int(v, self.ctx.i32_type(), "")
            .map_err(ir_err)
    }

    fn fptosi_i64(&self, v: FloatValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b
            .build_float_to_signed_int(v, self.ctx.i64_type(), "")
            .map_err(ir_err)
    }

    fn fptrunc_f32(&self, v: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.b
            .build_float_trunc(v, self.ctx.f32_type(), "")
            .map_err(ir_err)
    }

    fn trunc_i32(&self, v: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b
            .build_int_truncate(v, self.ctx.i32_type(), "")
            .map_err(ir_err)
    }

    fn trunc_i64(&self, v: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b
            .build_int_truncate(v, self.ctx.i64_type(), "")
            .map_err(ir_err)
    }

    fn zext_i64(&self, v: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b
            .build_int_z_extend(v, self.ctx.i64_type(), "")
            .map_err(ir_err)
    }

    fn zext_i128(&self, v: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        self.b
            .build_int_z_extend(v, self.ctx.i128_type(), "")
            .map_err(ir_err)
    }

    fn declare_intr(&self, name: &str, ty: FunctionType<'nv>) -> FunctionValue<'nv> {
        self.module
            .get_function(name)
            .unwrap_or_else(|| self.module.add_function(name, ty, None))
    }

    fn call_fn_f(
        &self,
        func: FunctionValue<'nv>,
        args: &[BasicMetadataValueEnum<'nv>],
    ) -> CodegenResult<FloatValue<'nv>> {
        self.b
            .build_call(func, args, "")
            .map_err(ir_err)?
            .try_as_basic_value()
            .basic()
            .map(BasicValueEnum::into_float_value)
            .ok_or_else(|| CodegenError::new("nvptx math helper returned void"))
    }

    fn call_f32_1(&self, name: &str, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        let f32_ty = self.ctx.f32_type();
        let f = self.declare_intr(name, f32_ty.fn_type(&[f32_ty.into()], false));
        self.call_fn_f(f, &[a.into()])
    }

    fn call_f64_1(&self, name: &str, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        let f64_ty = self.ctx.f64_type();
        let f = self.declare_intr(name, f64_ty.fn_type(&[f64_ty.into()], false));
        self.call_fn_f(f, &[a.into()])
    }

    fn fabs_f32(&self, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.call_f32_1("llvm.fabs.f32", a)
    }

    fn fabs_f64(&self, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.call_f64_1("llvm.fabs.f64", a)
    }

    fn sqrt_f32(&self, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.call_f32_1("llvm.sqrt.f32", a)
    }

    fn sqrt_f64(&self, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.call_f64_1("llvm.sqrt.f64", a)
    }

    fn rint_f32(&self, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.call_f32_1("llvm.rint.f32", a)
    }

    fn rint_f64(&self, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.call_f64_1("llvm.rint.f64", a)
    }

    fn trunc_f32(&self, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.call_f32_1("llvm.trunc.f32", a)
    }

    fn trunc_f64(&self, a: FloatValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        self.call_f64_1("llvm.trunc.f64", a)
    }

    fn copysign_f32(
        &self,
        mag: FloatValue<'nv>,
        sign: FloatValue<'nv>,
    ) -> CodegenResult<FloatValue<'nv>> {
        let f32_ty = self.ctx.f32_type();
        let f = self.declare_intr(
            "llvm.copysign.f32",
            f32_ty.fn_type(&[f32_ty.into(), f32_ty.into()], false),
        );
        self.call_fn_f(f, &[mag.into(), sign.into()])
    }

    fn copysign_f64(
        &self,
        mag: FloatValue<'nv>,
        sign: FloatValue<'nv>,
    ) -> CodegenResult<FloatValue<'nv>> {
        let f64_ty = self.ctx.f64_type();
        let f = self.declare_intr(
            "llvm.copysign.f64",
            f64_ty.fn_type(&[f64_ty.into(), f64_ty.into()], false),
        );
        self.call_fn_f(f, &[mag.into(), sign.into()])
    }

    fn fma_f32(
        &self,
        a: FloatValue<'nv>,
        b: FloatValue<'nv>,
        c: FloatValue<'nv>,
    ) -> CodegenResult<FloatValue<'nv>> {
        let f32_ty = self.ctx.f32_type();
        let f = self.declare_intr(
            "llvm.fma.f32",
            f32_ty.fn_type(&[f32_ty.into(), f32_ty.into(), f32_ty.into()], false),
        );
        self.call_fn_f(f, &[a.into(), b.into(), c.into()])
    }

    fn fma_f64(
        &self,
        a: FloatValue<'nv>,
        b: FloatValue<'nv>,
        c: FloatValue<'nv>,
    ) -> CodegenResult<FloatValue<'nv>> {
        let f64_ty = self.ctx.f64_type();
        let f = self.declare_intr(
            "llvm.fma.f64",
            f64_ty.fn_type(&[f64_ty.into(), f64_ty.into(), f64_ty.into()], false),
        );
        self.call_fn_f(f, &[a.into(), b.into(), c.into()])
    }

    fn ldexp_f32(&self, x: FloatValue<'nv>, exp: IntValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        let f32_ty = self.ctx.f32_type();
        let i32_ty = self.ctx.i32_type();
        let f = self.declare_intr(
            "llvm.ldexp.f32.i32",
            f32_ty.fn_type(&[f32_ty.into(), i32_ty.into()], false),
        );
        self.call_fn_f(f, &[x.into(), exp.into()])
    }

    fn ldexp_f64(&self, x: FloatValue<'nv>, exp: IntValue<'nv>) -> CodegenResult<FloatValue<'nv>> {
        let f64_ty = self.ctx.f64_type();
        let i32_ty = self.ctx.i32_type();
        let f = self.declare_intr(
            "llvm.ldexp.f64.i32",
            f64_ty.fn_type(&[f64_ty.into(), i32_ty.into()], false),
        );
        self.call_fn_f(f, &[x.into(), exp.into()])
    }

    fn fshl_i64(
        &self,
        a: IntValue<'nv>,
        b: IntValue<'nv>,
        sh: IntValue<'nv>,
    ) -> CodegenResult<IntValue<'nv>> {
        let i64_ty = self.ctx.i64_type();
        let f = self.declare_intr(
            "llvm.fshl.i64",
            i64_ty.fn_type(&[i64_ty.into(), i64_ty.into(), i64_ty.into()], false),
        );
        self.b
            .build_call(f, &[a.into(), b.into(), sh.into()], "")
            .map_err(ir_err)?
            .try_as_basic_value()
            .basic()
            .map(BasicValueEnum::into_int_value)
            .ok_or_else(|| CodegenError::new("llvm.fshl.i64 returned void"))
    }

    fn ctlz_i64(&self, a: IntValue<'nv>) -> CodegenResult<IntValue<'nv>> {
        let i64_ty = self.ctx.i64_type();
        let i1_ty = self.ctx.bool_type();
        let f = self.declare_intr(
            "llvm.ctlz.i64",
            i64_ty.fn_type(&[i64_ty.into(), i1_ty.into()], false),
        );
        self.b
            .build_call(f, &[a.into(), i1_ty.const_int(0, false).into()], "")
            .map_err(ir_err)?
            .try_as_basic_value()
            .basic()
            .map(BasicValueEnum::into_int_value)
            .ok_or_else(|| CodegenError::new("llvm.ctlz.i64 returned void"))
    }

    /// Evaluates a polynomial in Horner order using FMA (`coeffs[0]` is highest degree).
    fn horner_f32(&self, x: FloatValue<'nv>, coeffs: &[u32]) -> CodegenResult<FloatValue<'nv>> {
        let mut acc = self.f32_bits(coeffs[0]);
        for &c in &coeffs[1..] {
            acc = self.fma_f32(acc, x, self.f32_bits(c))?;
        }
        Ok(acc)
    }

    fn horner_f64(&self, x: FloatValue<'nv>, coeffs: &[u64]) -> CodegenResult<FloatValue<'nv>> {
        let mut acc = self.f64_bits(coeffs[0]);
        for &c in &coeffs[1..] {
            acc = self.fma_f64(acc, x, self.f64_bits(c))?;
        }
        Ok(acc)
    }
}
