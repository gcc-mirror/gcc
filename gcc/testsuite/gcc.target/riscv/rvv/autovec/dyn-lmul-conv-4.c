/* { dg-do compile } */
/* { dg-options "-O3 -march=rv64gcbv_zicond -mabi=lp64d -mrvv-max-lmul=conv-dynamic -Wno-compare-distinct-pointer-types" } */

int Perl_do_trans___trans_tmp_1;
char *Perl_do_trans_s;
void
Perl_do_trans_send ()
{
  int matches;
  short *tbl;
  while (Perl_do_trans_s < Perl_do_trans_send)
    if (tbl[*Perl_do_trans_s++])
      matches++;
  Perl_do_trans___trans_tmp_1 = matches;
}
