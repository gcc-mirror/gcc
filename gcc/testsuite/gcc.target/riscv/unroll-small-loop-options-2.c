/* { dg-do compile } */
/* { dg-options "-O2 -funroll-loops -fno-web -fno-rename-registers -fdump-rtl-web -fdump-rtl-rnreg" } */
/* { dg-skip-if "" { *-*-* } { "-flto" } } */

/* Preserve explicit command-line settings when enabling unrolling.  */

int
disabled_before (int x)
{
  return x + 1;
}

__attribute__ ((optimize ("unroll-all-loops")))
int
disabled_all (int x)
{
  return x + 2;
}

__attribute__ ((optimize ("web,rename-registers")))
int
enabled (int x)
{
  return x + 3;
}

int
disabled_after (int x)
{
  return x + 4;
}

/* { dg-final { scan-rtl-dump-not ";; Function disabled_" "web" } } */
/* { dg-final { scan-rtl-dump-not ";; Function disabled_" "rnreg" } } */
/* { dg-final { scan-rtl-dump ";; Function enabled " "web" } } */
/* { dg-final { scan-rtl-dump ";; Function enabled " "rnreg" } } */
