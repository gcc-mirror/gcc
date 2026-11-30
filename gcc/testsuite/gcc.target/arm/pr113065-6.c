/* PR target/113065: without casesi, as on Thumb-1, a switch on a 16-byte
   integer compares the index range by parts in the tablejump path.  */
/* { dg-do compile } */
/* { dg-require-effective-target arm_arch_v5te_thumb_ok } */
/* { dg-options "-O2" } */
/* { dg-add-options arm_arch_v5te_thumb } */

typedef __builtin_neon_uti u128;

extern void f0 (void), f1 (void), f2 (void), f3 (void), f4 (void), f5 (void);

void
sw (u128 x)
{
  switch (x)
    {
    case 1: f0 (); break;
    case 2: f1 (); break;
    case 3: f2 (); break;
    case 4: f3 (); break;
    case 5: f4 (); break;
    case 6: f5 (); break;
    default: break;
    }
}
