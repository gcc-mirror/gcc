/* PR debug/129349: same as pr129349-2.c, but for DWARF 4 where the split
   DWARF type unit lives in .debug_types.dwo.  */
/* { dg-do compile } */
/* { dg-require-effective-target elf } */
/* { dg-skip-if "split DWARF unsupported" { hppa*-*-hpux* powerpc*-ibm-aix* *-*-darwin* } } */
/* { dg-options "-gdwarf-4 -gsplit-dwarf -fdebug-types-section" } */
/* { dg-final { scan-assembler {\.section\t\.debug_types\.dwo,"eG",[@%]progbits,wt\.} { target gas } } } */

struct S { int a; int b; };
__attribute__((used)) struct S s = { 1, 2 };
