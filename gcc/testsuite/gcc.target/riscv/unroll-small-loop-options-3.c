/* { dg-do compile } */
/* { dg-options "-O2 -funroll-loops -fdump-rtl-web -fdump-rtl-rnreg" } */
/* { dg-skip-if "" { *-*-* } { "-flto" } } */

/* Explicit command-line unrolling enables both passes.  Function-specific
   settings must be honored without affecting the following functions.  */

int
enabled_before (int x)
{
  return x + 1;
}

__attribute__ ((optimize ("no-web")))
int
explicit_no_web (int x)
{
  return x + 2;
}

__attribute__ ((optimize ("no-rename-registers")))
int
explicit_no_rename (int x)
{
  return x + 3;
}

__attribute__ ((optimize ("no-web,no-rename-registers")))
int
explicit_neither (int x)
{
  return x + 4;
}

int
enabled_after (int x)
{
  return x + 5;
}

/* { dg-final { scan-rtl-dump ";; Function enabled_before " "web" } } */
/* { dg-final { scan-rtl-dump ";; Function enabled_before " "rnreg" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_no_web " "web" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_no_web " "rnreg" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_no_rename " "web" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_no_rename " "rnreg" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_neither " "web" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_neither " "rnreg" } } */
/* { dg-final { scan-rtl-dump ";; Function enabled_after " "web" } } */
/* { dg-final { scan-rtl-dump ";; Function enabled_after " "rnreg" } } */
