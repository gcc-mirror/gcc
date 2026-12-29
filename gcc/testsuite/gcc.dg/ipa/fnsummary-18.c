/* { dg-do compile } */
/* { dg-options "-O2 -fdump-ipa-fnsummary -fdump-ipa-inline-details" } */

extern int work (int);

int
many_conds (int x)
{
  int r = 0;
  if (x == 1) r += work (1);
  if (x == 2) r += work (2);
  if (x == 3) r += work (3);
  if (x == 4) r += work (4);
  if (x == 5) r += work (5);
  if (x == 6) r += work (6);
  if (x == 7) r += work (7);
  if (x == 8) r += work (8);
  if (x == 9) r += work (9);
  if (x == 10) r += work (10);
  if (x == 11) r += work (11);
  if (x == 12) r += work (12);
  if (x == 13) r += work (13);
  if (x == 14) r += work (14);
  if (x == 15) r += work (15);
  if (x == 16) r += work (16);
  if (x == 17) r += work (17);
  if (x == 18) r += work (18);
  if (x == 19) r += work (19);
  if (x == 20) r += work (20);
  if (x == 21) r += work (21);
  if (x == 22) r += work (22);
  if (x == 23) r += work (23);
  if (x == 24) r += work (24);
  if (x == 25) r += work (25);
  if (x == 26) r += work (26);
  if (x == 27) r += work (27);
  if (x == 28) r += work (28);
  if (x == 29) r += work (29);
  if (x == 30) r += work (30);
  if (x == 31) r += work (31);
  if (x == 32) r += work (32);
  if (x == 33) r += work (33);
  if (x == 34) r += work (34);
  if (x == 35) r += work (35);
  if (x == 36) r += work (36);
  return r;
}

int
caller (void)
{
  return many_conds (36);
}

/* { dg-final { scan-ipa-dump "op0 == 36" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0 == 36" "inline" } } */
/* { dg-final { scan-ipa-dump "Known to be false:\[^\n\]*op0 == 35" "inline" } } */
