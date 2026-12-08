/* PR debug/129349: the early-LTO type-unit sections must carry SHF_EXCLUDE
   so a non-plugin LTO link discards them together with the shared early-LTO
   debug sections they reference.  */
/* { dg-do compile } */
/* { dg-require-effective-target lto } */
/* { dg-options "-gdwarf-5 -O2 -fdebug-types-section -flto" } */
/* { dg-final { scan-assembler {\.section\t\.gnu\.debuglto_\.debug_info,"eG",[@%]progbits,wi\.} } } */

struct S { int a; int b; };
__attribute__((used)) struct S s = { 1, 2 };
