/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>
#include <optional>

struct IsaState;

namespace backend {

struct HartState;
struct ExecResult;

// PMP addresses form two parameterized ranges; other CSRs have fixed IDs.
constexpr unsigned CSR_PMPCFG0 = 0x3a0;
constexpr unsigned CSR_PMPADDR0 = 0x3b0;
enum CsrAddress : unsigned {
#define CSR(id, addr, ...) CSR_##id = addr,
#define STATE_CSR(id, addr, member, ...) CSR(id, addr, __VA_ARGS__)
#include "all.def"
#undef STATE_CSR
#undef CSR
};

enum class CsrOp { READ, WRITE, SWAP, SET, CLEAR };

void csr_init(HartState &hart);
// An illegal access has no effects. A pure write returns zero without reading.
std::optional<uint64_t> csr_access(HartState &hart, unsigned addr, CsrOp op,
                                   uint64_t src, ExecResult &effects);
void update_counters(HartState &hart, uint64_t inhibit,
                     const ExecResult &result);
// Observe the same CSR values without applying guest access permissions.
void snapshot_csrs(const HartState &hart, IsaState &state);

} // namespace backend
