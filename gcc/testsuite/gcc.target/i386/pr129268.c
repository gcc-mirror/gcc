/* PR target/129268 */
/* { dg-do run } */
/* { dg-options "-O1" } */

double f_b, main___trans_tmp_1, main_a = 3.0L;

int
main (void)
{
  {
    asm goto ("fsub %%st(1), %%st\n\tjmp %l[L]"
	      : "+t" (main_a), "+u" (f_b)
	      :
	      :
	      : L);
  L:
    main___trans_tmp_1 = main_a + f_b;
  }
  if (main___trans_tmp_1 != 3.0)
    __builtin_abort ();
  return 0;
}
