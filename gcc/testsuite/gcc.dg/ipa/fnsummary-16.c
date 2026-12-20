/* { dg-do compile } */
/* { dg-options "-O3 -fdump-ipa-fnsummary-details" } */

/* Verify that discrete singleton switch cases on an unknown-offset string
   pointer reuse NE_EXPR conditions in default: instead of allocating new
   LT_EXPR/GT_EXPR conditions, and that an 8-way switch fits within the
   default ipa-max-switch-predicate-bounds limit.  */

extern void dead_error (void);
extern int sink_a (const char *);
extern int sink_b (const char *);
extern int sink_c (const char *);
extern int sink_n (const char *);
extern int sink_o (const char *);
extern int sink_s (const char *);
extern int sink_t (const char *);
extern int sink_v (const char *);

int
dispatch_pct (const char *p, int n)
{
  int acc = 0;
  for (int i = 0; i < n; i++)
    {
      switch (p[i])
	{
	case 'a':
	  acc += sink_a (p + i);
	  break;
	case 'b':
	  acc += sink_b (p + i);
	  break;
	case 'c':
	  acc += sink_c (p + i);
	  break;
	case 'n':
	  acc += sink_n (p + i);
	  break;
	case 'o':
	  acc += sink_o (p + i);
	  break;
	case 's':
	  acc += sink_s (p + i);
	  break;
	case 't':
	  acc += sink_t (p + i);
	  break;
	case 'v':
	  acc += sink_v (p + i);
	  break;
	default:
	  dead_error ();
	  return -1;
	}
    }
  return acc;
}

/* { dg-final { scan-ipa-dump "op0\\\[ref \[^\n\]*unknown_offset\\\] != 97" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0\\\[ref \[^\n\]*unknown_offset\\\] != 98" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0\\\[ref \[^\n\]*unknown_offset\\\] != 99" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0\\\[ref \[^\n\]*unknown_offset\\\] != 110" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0\\\[ref \[^\n\]*unknown_offset\\\] != 111" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0\\\[ref \[^\n\]*unknown_offset\\\] != 115" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0\\\[ref \[^\n\]*unknown_offset\\\] != 116" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0\\\[ref \[^\n\]*unknown_offset\\\] != 118" "fnsummary" } } */
/* { dg-final { scan-ipa-dump-not "op0\\\[ref \[^\n\]*unknown_offset\\\] < 97" "fnsummary" } } */
/* { dg-final { scan-ipa-dump-not "op0\\\[ref \[^\n\]*unknown_offset\\\] > 99" "fnsummary" } } */
/* { dg-final { scan-ipa-dump-not "op0\\\[ref \[^\n\]*unknown_offset\\\] < 110" "fnsummary" } } */
/* { dg-final { scan-ipa-dump-not "op0\\\[ref \[^\n\]*unknown_offset\\\] > 111" "fnsummary" } } */
/* { dg-final { scan-ipa-dump-not "op0\\\[ref \[^\n\]*unknown_offset\\\] < 115" "fnsummary" } } */
/* { dg-final { scan-ipa-dump-not "op0\\\[ref \[^\n\]*unknown_offset\\\] > 116" "fnsummary" } } */
