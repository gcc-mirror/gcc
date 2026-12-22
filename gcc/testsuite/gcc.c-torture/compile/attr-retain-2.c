/* { dg-do compile { target gnu_retain } } */
/* { dg-final { scan-assembler ".text.used_fn,\"axR\"" } } */
/* { dg-final { scan-assembler ".text.used_fn2,\"axR\"" } } */
/* { dg-final { scan-assembler ".bss.used_bss,\"awR\"" } } */
/* { dg-final { scan-assembler ".bss.used_bss2,\"awR\"" } } */
/* { dg-final { scan-assembler ".data.used_data,\"awR\"" } } */
/* { dg-final { scan-assembler ".data.used_data2,\"awR\"" } } */
/* { dg-final { scan-assembler ".rodata.used_rodata,\"aR\"" } } */
/* { dg-final { scan-assembler ".rodata.used_rodata2,\"aR\"" } } */
/* { dg-final { scan-assembler ".bss.used_lcomm,\"awR\"" { target arm-*-* } } } */
/* { dg-final { scan-assembler ".bss.used_lcomm2,\"awR\"" { target arm-*-* } } } */
/* { dg-final { scan-assembler ".data.used_foo_sec,\"awR\"" } } */
/* { dg-options "-ffunction-sections -fdata-sections" } */
/* Prevent readonly data from being put in writable sdata for 32-bit powerpc. */
/* { dg-options "-ffunction-sections -fdata-sections -G0" { target { powerpc*-*-* && ilp32 } } } */
/* Alpha and ia64 place small objects in gp-relative sdata/sbss, which carry an
   extra "s" section flag the scans do not match. */
/* { dg-additional-options "-G0" { target { alpha*-*-* || ia64-*-* } } } */

#include "attr-retain-1.c"
