/* PR debug/129349: split-DWARF type units reference the shared .dwo debug
   sections (.debug_abbrev.dwo, .debug_line.dwo, ...), which are marked
   SHF_EXCLUDE, so the type-unit COMDAT section must be excluded as well.
   Sun as spells SHF_EXCLUDE as #exclude and quotes the section name, so
   only check the flags with GNU as.  */
/* { dg-do compile } */
/* { dg-require-effective-target elf } */
/* { dg-require-effective-target comdat_group } */
/* { dg-skip-if "split DWARF unsupported" { hppa*-*-hpux* powerpc*-ibm-aix* *-*-darwin* mcore*-*-elf } } */
/* { dg-options "-gdwarf-5 -gsplit-dwarf -fdebug-types-section" } */
/* { dg-final { scan-assembler {\.section\t"?\.debug_info\.dwo"?,"eG",[@%]progbits,wi\.} { target { gas && gas_section_exclude } } } } */

struct S { int a; int b; };
__attribute__((used)) struct S s = { 1, 2 };
