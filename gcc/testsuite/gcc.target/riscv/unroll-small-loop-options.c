/* { dg-do compile } */
/* { dg-options "-O2 -fdump-rtl-web -fdump-rtl-rnreg" } */
/* { dg-skip-if "" { *-*-* } { "-flto" } } */
/* { dg-skip-if "requires default unrolling options" { *-*-* } { "-funroll-loops" "-funroll-all-loops" } { "" } } */

/* Implicit small loop unrolling must not enable web or register renaming.
   Explicit unrolling enables both unless they are explicitly disabled.  */

int
default_before (int x)
{
  return x + 1;
}

__attribute__ ((optimize ("unroll-loops")))
int
explicit_unroll (int x)
{
  return x + 2;
}

__attribute__ ((optimize ("unroll-all-loops")))
int
explicit_unroll_all (int x)
{
  return x + 3;
}

__attribute__ ((optimize ("unroll-loops,no-web")))
int
explicit_no_web (int x)
{
  return x + 4;
}

__attribute__ ((optimize ("unroll-loops,no-rename-registers")))
int
explicit_no_rename (int x)
{
  return x + 5;
}

__attribute__ ((optimize ("no-unroll-loops,web")))
int
explicit_web (int x)
{
  return x + 6;
}

__attribute__ ((optimize ("no-unroll-loops,rename-registers")))
int
explicit_rename (int x)
{
  return x + 7;
}

__attribute__ ((optimize ("no-unroll-loops")))
int
explicit_no_unroll (int x)
{
  return x + 8;
}

int
default_after (int x)
{
  return x + 9;
}

/* { dg-final { scan-rtl-dump-not ";; Function default_before " "web" } } */
/* { dg-final { scan-rtl-dump-not ";; Function default_before " "rnreg" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_unroll " "web" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_unroll " "rnreg" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_unroll_all " "web" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_unroll_all " "rnreg" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_no_web " "web" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_no_web " "rnreg" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_no_rename " "web" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_no_rename " "rnreg" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_web " "web" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_web " "rnreg" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_rename " "web" } } */
/* { dg-final { scan-rtl-dump ";; Function explicit_rename " "rnreg" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_no_unroll " "web" } } */
/* { dg-final { scan-rtl-dump-not ";; Function explicit_no_unroll " "rnreg" } } */
/* { dg-final { scan-rtl-dump-not ";; Function default_after " "web" } } */
/* { dg-final { scan-rtl-dump-not ";; Function default_after " "rnreg" } } */
