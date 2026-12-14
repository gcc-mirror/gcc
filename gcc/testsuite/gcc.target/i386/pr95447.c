/* PR target/95447 */
/* { dg-do compile } */
/* { dg-options "-O2 -minline-all-stringops" } */

extern void bar (void);

void
func (char *d, unsigned int l)
{
  if (__builtin_strncmp (d, "foo", l))
    bar ();
}

/* { dg-final { scan-assembler "repz\[ \t\]+cmpsb" } } */
/* { dg-final { scan-assembler-not "\tset\[a-z\]+\t" } } */
/* { dg-final { scan-assembler-not "\tsbb\[bwlq\]?\t" } } */
/* { dg-final { scan-assembler-not "\ttest\[bwlq\]?\t" } } */
/* { dg-final { scan-assembler-not "\tcmpb\t" } } */
