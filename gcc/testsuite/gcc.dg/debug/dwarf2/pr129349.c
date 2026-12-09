/* PR debug/129349: the early-LTO type-unit sections must carry SHF_EXCLUDE
   so a non-plugin LTO link discards them together with the shared early-LTO
   debug sections they reference.  */
/* { dg-do compile } */
/* { dg-require-effective-target lto } */
/* { dg-require-effective-target elf } */
/* { dg-require-effective-target comdat_group } */
/* { dg-skip-if "section flags not emitted" { mcore*-*-elf } } */
/* { dg-options "-gdwarf-5 -O2 -fdebug-types-section -flto" } */
/* { dg-final { scan-assembler {\.section\t"?\.gnu\.debuglto_\.debug_info"?,"eG",[@%]progbits,wi\.} { target { gas && gas_section_exclude } } } } */

struct S { int a; int b; };
__attribute__((used)) struct S s = { 1, 2 };
