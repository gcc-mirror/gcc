/* Definition of data structure of RISC-V cores for GNU compiler.
   Copyright (C) 2026-2027 Free Software Foundation, Inc.

This file is part of GCC.

GCC is free software; you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation; either version 3, or (at your option)
any later version.

GCC is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with GCC; see the file COPYING3.  If not see
<http://www.gnu.org/licenses/>.  */

#ifndef GCC_RISCV_CORES_H
#define GCC_RISCV_CORES_H

/* Options that a RISCV_CORE entry gives after its tune, in any order.  */
namespace riscv_cpu {

/* Features of a CPU that are not part of its ISA string.  */
enum class feature
{
  /* Misaligned scalar memory accesses work and are fast.  */
  unaligned_scalar_mem,
  /* Element-misaligned vector memory accesses work and are fast.  */
  unaligned_vector_mem
};

/* A set of features, e.g. features ({feature::unaligned_scalar_mem}).  */
class features
{
public:
  constexpr features () : m_bits (0) {}

  constexpr features (std::initializer_list<feature> list) : m_bits (0)
  {
    for (feature f : list)
      m_bits |= bit (f);
  }

  constexpr bool test (feature f) const { return (m_bits & bit (f)) != 0; }

private:
  static constexpr unsigned
  bit (feature f)
  {
    return 1U << static_cast<unsigned> (f);
  }

  unsigned m_bits;
};

/* Hardware errata, see riscv-errata.def.  */
enum class erratum
{
#define RISCV_ERRATUM(ID, NAME, VAR) ID,
#include "riscv-errata.def"
};

static constexpr unsigned num_errata = 0
#define RISCV_ERRATUM(ID, NAME, VAR) + 1
#include "riscv-errata.def"
  ;

/* A set of errata, e.g. errata ({erratum::SIFIVE_MAL_9174}).  */
class errata
{
public:
  constexpr errata () : m_bits (0) {}

  constexpr errata (std::initializer_list<erratum> list) : m_bits (0)
  {
    for (erratum e : list)
      m_bits |= bit (e);
  }

  constexpr bool test (erratum e) const { return (m_bits & bit (e)) != 0; }

private:
  static_assert (num_errata <= 64, "too many errata");

  static constexpr unsigned long long
  bit (erratum e)
  {
    return 1ULL << static_cast<unsigned> (e);
  }

  unsigned long long m_bits;
};

/* The type of the mvendorid, marchid and mimpid registers, the same as
   riscv_core_id_t.  */
typedef unsigned long long core_id;

/* A register value that has not been recorded.  */
static constexpr core_id unknown_id = (core_id) -1;

/* The JEDEC vendor IDs that mvendorid reads.  */
enum class vendor : core_id
{
  gaisler = 0x324,
  sifive = 0x489,
  spacemit = 0x710
};

/* What a core reports in its mvendorid, marchid and mimpid registers,
   e.g. ids (vendor::sifive, 0x8000000000000007ULL, 0x4210427ULL).  */
struct ids
{
  constexpr ids ()
    : mvendorid (unknown_id), marchid (unknown_id), mimpid (unknown_id)
  {
  }

  constexpr ids (vendor v, core_id arch, core_id impl)
    : mvendorid (static_cast<core_id> (v)), marchid (arch), mimpid (impl)
  {
  }

  core_id mvendorid;
  core_id marchid;
  core_id mimpid;
};

} // namespace riscv_cpu

/* Information about one CPU we know about, see RISCV_CORE in
   riscv-cores.def.  */
struct riscv_cpu_info
{
  /* This CPU's canonical name.  */
  const char *name;

  /* Default arch for this CPU, could be NULL if no default arch.  */
  const char *arch;

  /* Which automaton to use for tuning.  */
  const char *tune;

  /* What the CPU can do that is not in its ISA string.  */
  riscv_cpu::features features;

  /* The hardware errata of the CPU that GCC can work around.  */
  riscv_cpu::errata errata;

  /* What the CPU reports in its identification registers.  */
  riscv_cpu::ids ids;

  /* OPTS are riscv_cpu::* options, in any order.  */
  template <typename... T>
  constexpr riscv_cpu_info (const char *name_, const char *arch_,
			    const char *tune_, T... opts)
    : name (name_), arch (arch_), tune (tune_)
  {
    set (opts...);
  }

private:
  constexpr void set () {}

  template <typename T, typename... R>
  constexpr void set (T opt, R... rest)
  {
    apply (opt);
    set (rest...);
  }

  constexpr void apply (riscv_cpu::features f) { features = f; }
  constexpr void apply (riscv_cpu::errata e) { errata = e; }
  constexpr void apply (riscv_cpu::ids i) { ids = i; }
};

#endif /* GCC_RISCV_CORES_H */
