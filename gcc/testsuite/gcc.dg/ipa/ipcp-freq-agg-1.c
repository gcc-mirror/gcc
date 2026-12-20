/* PR ipa/127171 */
/* { dg-do compile } */
/* { dg-options "-O3 -fno-inline -fdump-ipa-cp-details" } */

/* Verify that when an aggregate parameter lattice overflows
   param_ipa_cp_value_list_size (default 8), IPA-CP recovers the most frequent
   values shared across multiple callers.  */

extern int sink (int);

struct S
{
  int tag;
  int pad;
};

static int
dispatch (const struct S *s, int x)
{
  int acc = 0;
  int t = s->tag;
  for (int i = 0; i < 8; i++)
    if (t == 42)
      acc += sink (x + i);
    else
      {
	acc += sink (t + i);
	acc += sink (x - i);
	acc += sink (t * 3 + i);
	acc += sink (x + t);
      }
  return acc;
}

#define CALL_RARE(N) int c##N (int x) { struct S s = { N, x }; return dispatch (&s, x); }
CALL_RARE(1)
CALL_RARE(2)
CALL_RARE(3)
CALL_RARE(4)
CALL_RARE(5)
CALL_RARE(6)
CALL_RARE(7)
CALL_RARE(8)
CALL_RARE(9)

int h1 (int x) { struct S s = { 42, x }; return dispatch (&s, x) + 1; }
int h2 (int x) { struct S s = { 42, x }; return dispatch (&s, x) + 2; }
int h3 (int x) { struct S s = { 42, x }; return dispatch (&s, x) + 3; }
int h4 (int x) { struct S s = { 42, x }; return dispatch (&s, x) + 4; }
int h5 (int x) { struct S s = { 42, x }; return dispatch (&s, x) + 5; }

/* { dg-final { scan-ipa-dump "Recovered 1 frequent aggregate values for overflowed param 0 offset 0 of dispatch" "cp" } } */
/* { dg-final { scan-ipa-dump "Creating a specialized node of dispatch" "cp" } } */
