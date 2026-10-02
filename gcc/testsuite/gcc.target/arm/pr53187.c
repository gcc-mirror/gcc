/* PR target/53187 */
/* { dg-do compile } */
/* { dg-skip-if "-mpure-code supports M-profile only" { *-*-* } { "-mpure-code" } } */
/* { dg-require-effective-target arm_arch_v7a_fp_hard_ok } */
/* { dg-options "-O2" } */
/* { dg-add-options arm_arch_v7a_fp_hard } */

void bar (int);

void
foo (int x, double y, double z)
{
  _Bool t = z >= y;
  if (!t || x)
    bar (t ? 1 : 16);
}
