/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <autoconf.h>

#ifdef CONFIG_SOFT_BACKEND

#include "model/backend/bits.hpp"
#include "model/backend/encoding.hpp"
#include "model/backend/exec.hpp"
#include "model/backend/port.hpp"

extern "C" {
#include <softfloat.h>
}

namespace backend {

namespace {

constexpr uint64_t FP32_SIGN = 1ull << 31;
constexpr uint64_t FP64_SIGN = 1ull << 63;
constexpr uint64_t FP32_BOX = ~0ull << 32;

inline bool fp_on(const HartState &hart) {
  return (hart.csr.mstatus & MSTATUS_FS) != 0;
}

inline void fp_dirty(HartState &hart) {
  hart.csr.mstatus = (hart.csr.mstatus & ~MSTATUS_FS) | MSTATUS_FS_DIRTY;
}

inline bool fp_round(ExecContext &ctx, unsigned rm) {
  if (rm == 7) {
    rm = static_cast<unsigned>(ctx.hart.csr.frm);
  }
  if (rm > 4) {
    return false;
  }
  softfloat_roundingMode = static_cast<uint_fast8_t>(rm);
  softfloat_detectTininess = softfloat_tininess_afterRounding;
  return true;
}

inline void fp_begin() { softfloat_exceptionFlags = 0; }

inline void fp_finish(ExecContext &ctx, bool writes_fpr) {
  uint_fast8_t flags =
      static_cast<uint_fast8_t>(softfloat_exceptionFlags & FLAGS_MASK);
  if (flags != 0) {
    ctx.hart.csr.fflags |= flags;
    fp_dirty(ctx.hart);
  }
  if (writes_fpr) {
    fp_dirty(ctx.hart);
  }
  softfloat_exceptionFlags = 0;
}

inline ExecResult fp_require(ExecContext &ctx) {
  return fp_on(ctx.hart) ? ExecResult{} : exec_fault(EXC_ILLEGAL, ctx.inst);
}

inline ExecResult fp_require(ExecContext &ctx, unsigned rm) {
  if (!fp_on(ctx.hart) || !fp_round(ctx, rm)) {
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  }
  return {};
}

inline uint64_t fp32_read(const HartState &hart, uint8_t rs) {
  uint64_t value = hart.fpr[rs];
  if ((value & FP32_BOX) != FP32_BOX) {
    return 0x7fc00000ull;
  }
  return static_cast<uint32_t>(value);
}

inline void fp32_write(HartState &hart, uint8_t rd, uint64_t value) {
  hart.fpr[rd] = FP32_BOX | static_cast<uint32_t>(value);
}

inline uint64_t fp64_read(const HartState &hart, uint8_t rs) {
  return hart.fpr[rs];
}

inline void fp64_write(HartState &hart, uint8_t rd, uint64_t value) {
  hart.fpr[rd] = value;
}

inline uint64_t fp_sign(unsigned mant, unsigned exp) {
  return 1ull << (mant + exp);
}

inline uint64_t fp_exp_mask(unsigned mant, unsigned exp) {
  return ((1ull << exp) - 1ull) << mant;
}

inline uint64_t fp_mant_mask(unsigned mant) { return (1ull << mant) - 1ull; }

inline bool fp_nan(uint64_t bits, unsigned mant, unsigned exp) {
  uint64_t exp_mask = fp_exp_mask(mant, exp);
  return (bits & exp_mask) == exp_mask && (bits & fp_mant_mask(mant)) != 0;
}

inline bool fp_snan(uint64_t bits, unsigned mant, unsigned exp) {
  return fp_nan(bits, mant, exp) && (bits & (1ull << (mant - 1))) == 0;
}

inline uint64_t fp_canonical(unsigned mant, unsigned exp) {
  return fp_exp_mask(mant, exp) | (1ull << (mant - 1));
}

inline uint64_t fp_class(uint64_t bits, unsigned mant, unsigned exp) {
  uint64_t exp_max = (1ull << exp) - 1ull;
  bool sign = (bits & fp_sign(mant, exp)) != 0;
  uint64_t exponent = (bits >> mant) & exp_max;
  uint64_t fraction = bits & fp_mant_mask(mant);
  int cls = 0;
  if (exponent == exp_max) {
    if (fraction != 0) {
      cls = fp_snan(bits, mant, exp) ? 8 : 9;
    } else {
      cls = sign ? 0 : 7;
    }
  } else if (exponent == 0) {
    if (fraction != 0) {
      cls = sign ? 2 : 5;
    } else {
      cls = sign ? 3 : 4;
    }
  } else {
    cls = sign ? 1 : 6;
  }
  return 1ull << cls;
}

inline uint64_t fp_minmax(uint64_t lhs, uint64_t rhs, bool max, unsigned mant,
                          unsigned exp, bool (*less)(uint64_t, uint64_t)) {
  uint64_t sign = fp_sign(mant, exp);
  if (fp_snan(lhs, mant, exp) || fp_snan(rhs, mant, exp)) {
    softfloat_exceptionFlags |= softfloat_flag_invalid;
  }
  bool lhs_nan = fp_nan(lhs, mant, exp);
  bool rhs_nan = fp_nan(rhs, mant, exp);
  if (lhs_nan && rhs_nan) {
    return fp_canonical(mant, exp);
  }
  if (lhs_nan) {
    return rhs;
  }
  if (rhs_nan) {
    return lhs;
  }
  if ((lhs & ~sign) == 0 && (rhs & ~sign) == 0) {
    return max ? (lhs & rhs) : (lhs | rhs);
  }
  bool lhs_less = less(lhs, rhs);
  return max ? (lhs_less ? rhs : lhs) : (lhs_less ? lhs : rhs);
}

inline uint64_t inject(uint64_t lhs, uint64_t rhs, uint64_t sign, bool negate,
                       bool xor_sign) {
  uint64_t selected = xor_sign ? (lhs ^ rhs) : (negate ? ~rhs : rhs);
  return (lhs & ~sign) | (selected & sign);
}

inline bool f32_less(uint64_t lhs, uint64_t rhs) {
  return f32_lt_quiet(float32_t{static_cast<uint32_t>(lhs)},
                      float32_t{static_cast<uint32_t>(rhs)});
}

inline bool f64_less(uint64_t lhs, uint64_t rhs) {
  return f64_lt_quiet(float64_t{lhs}, float64_t{rhs});
}

inline ExecResult load_fp(ExecContext &ctx, const IOperands &op, unsigned size,
                          bool single) {
  ExecResult fault = fp_require(ctx);
  if (fault.fault) {
    // Preserve the expanded FLD in tval for C.FLD and C.FLDSP.
    if (ctx.len == 2)
      fault.tval = (op.imm << 20) | (op.rs1 << 15) | (op.rd << 7) | 0x3007;
    return fault;
  }
  uint64_t addr = ctx.read(op.rs1) + op.imm;
  uint64_t raw = 0;
  fault = ctx.port.load(ctx.hart, addr, size, raw);
  if (fault.fault)
    return fault;
  if (single) {
    fp32_write(ctx.hart, op.rd, raw);
  } else {
    fp64_write(ctx.hart, op.rd, raw);
  }
  fp_dirty(ctx.hart);
  return fault;
}

inline ExecResult store_fp(ExecContext &ctx, const SOperands &op, unsigned size,
                           bool single) {
  ExecResult fault = fp_require(ctx);
  if (fault.fault) {
    // Preserve the expanded FSD in tval for C.FSD and C.FSDSP.
    if (ctx.len == 2)
      fault.tval = ((op.imm >> 5) << 25) | (op.rs2 << 20) | (op.rs1 << 15) |
                   ((op.imm & 31) << 7) | 0x3027;
    return fault;
  }
  uint64_t addr = ctx.read(op.rs1) + op.imm;
  uint64_t raw = ctx.hart.fpr[op.rs2];
  if (single) {
    raw = static_cast<uint32_t>(raw);
  }
  return ctx.port.store(ctx.hart, addr, size, raw);
}

template <typename Op>
inline ExecResult binary_fp(ExecContext &ctx, const FpBinaryOperands &op,
                            bool single, Op operation) {
  ExecResult fault = fp_require(ctx, op.rm);
  if (fault.fault)
    return fault;
  fp_begin();
  uint64_t lhs =
      single ? fp32_read(ctx.hart, op.rs1) : fp64_read(ctx.hart, op.rs1);
  uint64_t rhs =
      single ? fp32_read(ctx.hart, op.rs2) : fp64_read(ctx.hart, op.rs2);
  uint64_t result = operation(lhs, rhs);
  if (single) {
    fp32_write(ctx.hart, op.rd, result);
  } else {
    fp64_write(ctx.hart, op.rd, result);
  }
  fp_finish(ctx, true);
  return {};
}

inline ExecResult fma(ExecContext &ctx, const FpFmaOperands &op, bool single,
                      bool neg_product, bool neg_addend) {
  ExecResult fault = fp_require(ctx, op.rm);
  if (fault.fault)
    return fault;
  fp_begin();
  uint64_t sign = single ? FP32_SIGN : FP64_SIGN;
  uint64_t lhs =
      single ? fp32_read(ctx.hart, op.rs1) : fp64_read(ctx.hart, op.rs1);
  uint64_t rhs =
      single ? fp32_read(ctx.hart, op.rs2) : fp64_read(ctx.hart, op.rs2);
  uint64_t add =
      single ? fp32_read(ctx.hart, op.rs3) : fp64_read(ctx.hart, op.rs3);
  if (neg_product) {
    lhs ^= sign;
  }
  if (neg_addend) {
    add ^= sign;
  }
  uint64_t result = 0;
  if (single) {
    result = f32_mulAdd(float32_t{static_cast<uint32_t>(lhs)},
                        float32_t{static_cast<uint32_t>(rhs)},
                        float32_t{static_cast<uint32_t>(add)})
                 .v;
    fp32_write(ctx.hart, op.rd, result);
  } else {
    result = f64_mulAdd(float64_t{lhs}, float64_t{rhs}, float64_t{add}).v;
    fp64_write(ctx.hart, op.rd, result);
  }
  fp_finish(ctx, true);
  return {};
}

template <typename Op>
inline ExecResult to_int(ExecContext &ctx, const FpUnaryOperands &op, bool word,
                         Op operation) {
  ExecResult fault = fp_require(ctx, op.rm);
  if (fault.fault)
    return fault;
  fp_begin();
  uint64_t result = operation();
  if (word) {
    result = sext(result, 32);
  }
  ctx.hart.gpr.write(op.rd, result);
  fp_finish(ctx, false);
  return {};
}

template <typename Op>
inline ExecResult from_int(ExecContext &ctx, const FpUnaryOperands &op,
                           bool single, Op operation) {
  ExecResult fault = fp_require(ctx, op.rm);
  if (fault.fault)
    return fault;
  fp_begin();
  uint64_t value = ctx.read(op.rs1);
  uint64_t result = operation(value);
  if (single) {
    fp32_write(ctx.hart, op.rd, result);
  } else {
    fp64_write(ctx.hart, op.rd, result);
  }
  fp_finish(ctx, true);
  return {};
}

inline ExecResult cmp(ExecContext &ctx, const ROperands &op, bool single,
                      bool (*operation)(uint64_t, uint64_t)) {
  ExecResult fault = fp_require(ctx);
  if (fault.fault)
    return fault;
  fp_begin();
  uint64_t lhs =
      single ? fp32_read(ctx.hart, op.rs1) : fp64_read(ctx.hart, op.rs1);
  uint64_t rhs =
      single ? fp32_read(ctx.hart, op.rs2) : fp64_read(ctx.hart, op.rs2);
  ctx.hart.gpr.write(op.rd, operation(lhs, rhs) ? 1 : 0);
  fp_finish(ctx, false);
  return {};
}

inline ExecResult sgnj(ExecContext &ctx, const ROperands &op, bool single,
                       bool negate, bool xor_sign) {
  ExecResult fault = fp_require(ctx);
  if (fault.fault)
    return fault;
  uint64_t sign = single ? FP32_SIGN : FP64_SIGN;
  uint64_t lhs =
      single ? fp32_read(ctx.hart, op.rs1) : fp64_read(ctx.hart, op.rs1);
  uint64_t rhs =
      single ? fp32_read(ctx.hart, op.rs2) : fp64_read(ctx.hart, op.rs2);
  uint64_t result = inject(lhs, rhs, sign, negate, xor_sign);
  if (single) {
    fp32_write(ctx.hart, op.rd, result);
  } else {
    fp64_write(ctx.hart, op.rd, result);
  }
  fp_dirty(ctx.hart);
  return {};
}

inline bool eq32(uint64_t lhs, uint64_t rhs) {
  return f32_eq(float32_t{static_cast<uint32_t>(lhs)},
                float32_t{static_cast<uint32_t>(rhs)});
}
inline bool lt32(uint64_t lhs, uint64_t rhs) {
  return f32_lt(float32_t{static_cast<uint32_t>(lhs)},
                float32_t{static_cast<uint32_t>(rhs)});
}
inline bool le32(uint64_t lhs, uint64_t rhs) {
  return f32_le(float32_t{static_cast<uint32_t>(lhs)},
                float32_t{static_cast<uint32_t>(rhs)});
}
inline bool eq64(uint64_t lhs, uint64_t rhs) {
  return f64_eq(float64_t{lhs}, float64_t{rhs});
}
inline bool lt64(uint64_t lhs, uint64_t rhs) {
  return f64_lt(float64_t{lhs}, float64_t{rhs});
}
inline bool le64(uint64_t lhs, uint64_t rhs) {
  return f64_le(float64_t{lhs}, float64_t{rhs});
}

} // namespace

} // namespace backend

#endif
