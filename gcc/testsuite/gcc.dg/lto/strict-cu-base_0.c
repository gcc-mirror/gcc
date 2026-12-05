/* { dg-lto-do link } */
/* { dg-require-effective-target global_constructor } */
/* { dg-lto-options { { -O2 -flto -flto-partition=one -gdwarf-2 -gstrict-dwarf -dA -save-temps -r -nostdlib } } } */
/* { dg-extra-ld-options "-flinker-output=nolto-rel" } */

extern void die (void) __attribute__ ((cold, noreturn));
extern int f (void);
int x;

static void __attribute__ ((constructor))
c1 (void)
{
  if (f ())
    die ();
  x = 1;
}

static void __attribute__ ((constructor))
c2 (void)
{
  if (f ())
    die ();
  x = 2;
}

/* { dg-final { scan-lto-assembler {DW_AT_comp_dir[^\n]*\n[^\n]*DW_AT_stmt_list} } } */
