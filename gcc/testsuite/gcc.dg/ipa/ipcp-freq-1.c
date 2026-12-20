/* PR ipa/127171 */
/* { dg-do compile } */
/* { dg-options "-O3 -fno-inline -fdump-ipa-cp-details" } */

/* Verify that when a scalar parameter lattice overflows
   param_ipa_cp_value_list_size (default 8), IPA-CP recovers the most frequent
   values shared across multiple callers and specializes them.  */

extern int sink (const char *, int);

static int
match_str (const char *p, int n)
{
  int acc = 0;
  for (int i = 0; i < n; i++)
    {
      if (*p == '\0')
	break;
      acc += sink (p, i);
      p = __builtin_strchr (p, ' ');
      if (!p)
	break;
      ++p;
    }
  return acc;
}

int c1 (int n) { return match_str ("alpha one", n); }
int c2 (int n) { return match_str ("beta two", n); }
int c3 (int n) { return match_str ("gamma three", n); }
int c4 (int n) { return match_str ("delta four", n); }
int c5 (int n) { return match_str ("epsilon five", n); }
int c6 (int n) { return match_str ("zeta six", n); }
int c7 (int n) { return match_str ("eta seven", n); }
int c8 (int n) { return match_str ("theta eight", n); }
int c9 (int n) { return match_str ("iota nine", n); }

int h1 (int n) { return match_str ("hotword", n) + 1; }
int h2 (int n) { return match_str ("hotword", n) + 2; }
int h3 (int n) { return match_str ("hotword", n) + 3; }
int h4 (int n) { return match_str ("hotword", n) + 4; }
int h5 (int n) { return match_str ("hotword", n) + 5; }

/* { dg-final { scan-ipa-dump "Recovered 1 frequent values for overflowed param 0 of match_str" "cp" } } */
/* { dg-final { scan-ipa-dump "Creating a specialized node of match_str" "cp" } } */
