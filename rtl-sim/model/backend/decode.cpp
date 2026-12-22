/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/backend/decode.hpp"

#include "model/backend/encoding.hpp"
#include "model/backend/instr/c/formats.hpp"
#include "model/backend/instr/formats.hpp"

#include <array>

namespace backend {

// The decoder signature determines which operand type its executor accepts.
template <class T> T operand_type(bool (*)(uint32_t, T &));
template <auto Decode> using Decoded = decltype(operand_type(Decode));

#define INSTR(name, pattern, decoder, executor)                                \
  ExecResult exec_##executor(ExecContext &, const Decoded<decode_##decoder> &);
#include "instr/all.def"
#undef INSTR

namespace {

// Specialize the pair at compile time. Only the table lookup is indirect.
// A reserved encoding traps without trying a less specific pattern.
template <auto Decode, auto Exec> ExecResult run(ExecContext &ctx) {
  Decoded<Decode> op;
  if (!Decode(ctx.inst, op))
    return exec_fault(EXC_ILLEGAL, ctx.inst);
  return Exec(ctx, op);
}

struct Entry {
  uint32_t key = 0;
  uint32_t mask = 0;
  Execute exec{};

  constexpr Entry() = default;

  constexpr Entry(const char *pattern, Execute exec) : exec(exec) {
    unsigned count = 0;
    for (; *pattern; ++pattern) {
      if (*pattern == ' ')
        continue;
      if (*pattern != '0' && *pattern != '1' && *pattern != '?')
        throw "invalid instruction bit";
      key = (key << 1) | (*pattern == '1');
      mask = (mask << 1) | (*pattern != '?');
      ++count;
    }
    bool compressed = (key & 3) != 3;
    uint32_t fixed = compressed ? 3 : 0x7f;
    if (count != (compressed ? 16u : 32u) || (mask & fixed) != fixed)
      throw "expected a fixed 16-bit quadrant or 32-bit opcode";
  }
};

#define INSTR(name, pattern, decoder, executor)                                \
  {pattern, run<decode_##decoder, exec_##executor>},
constexpr Entry PATTERNS[] = {
#include "instr/all.def"
};
#undef INSTR

// 32 major opcodes and three compressed quadrants. Within each row index
// by funct3, which occupies a different position in the two encodings.
constexpr unsigned OPCODES = 32;
constexpr unsigned ROWS = OPCODES + 3;
constexpr unsigned FUNCT3_COUNT = 8;

constexpr unsigned row(uint32_t inst) {
  return (inst & 3) == 3 ? bits(inst, 6, 2) : OPCODES + (inst & 3);
}

constexpr unsigned funct3(uint32_t value, unsigned op) {
  return op < OPCODES ? bits(value, 14, 12) : bits(value, 15, 13);
}

constexpr bool matches_funct3(const Entry &entry, unsigned op, unsigned f) {
  return (f & funct3(entry.mask, op)) == funct3(entry.key, op);
}

// A wildcard funct3 may put a pattern in several buckets. Only reserve
// space for the candidates actually present in this build.
constexpr unsigned candidate_count() {
  unsigned count = 0;
  for (const auto &entry : PATTERNS)
    for (unsigned f = 0; f < FUNCT3_COUNT; ++f)
      count += matches_funct3(entry, row(entry.key), f);
  return count;
}

struct DecodeTable {
  std::array<Entry, candidate_count()> entries{};
  std::array<unsigned, ROWS * FUNCT3_COUNT + 1> offsets{};

  constexpr DecodeTable() {
    unsigned next = 0;
    for (unsigned op = 0; op < ROWS; ++op) {
      for (unsigned f = 0; f < FUNCT3_COUNT; ++f) {
        unsigned bucket = op * FUNCT3_COUNT + f;
        for (const auto &entry : PATTERNS) {
          if (row(entry.key) != op || !matches_funct3(entry, op, f))
            continue;
          // Keep list order: a specific pattern may precede a fallback.
          for (unsigned i = offsets[bucket]; i < next; ++i) {
            const auto &prev = entries[i];
            if ((entry.mask & prev.mask) == prev.mask &&
                (entry.key & prev.mask) == prev.key)
              throw "instruction hidden by an earlier pattern";
          }
          entries[next++] = entry;
        }
        offsets[bucket + 1] = next;
      }
    }
  }
};

constexpr DecodeTable TABLE;

} // namespace

Execute decode(uint32_t inst) {
  unsigned op = row(inst);
  unsigned bucket = op * FUNCT3_COUNT + funct3(inst, op);
  for (unsigned i = TABLE.offsets[bucket]; i < TABLE.offsets[bucket + 1]; ++i) {
    const auto &entry = TABLE.entries[i];
    if ((inst & entry.mask) == entry.key)
      return entry.exec;
  }
  return nullptr;
}

} // namespace backend
