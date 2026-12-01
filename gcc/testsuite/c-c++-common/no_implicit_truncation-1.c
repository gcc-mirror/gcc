/* Test warnings for implicit conversions involving
   no_implicit_truncation types.  */
/* { dg-do compile } */
/* { dg-options "" { target c } } */
/* { dg-options "-std=c++23" { target c++ } } */

typedef long long time_ll_t __attribute__ ((no_implicit_truncation));
typedef unsigned long long time_ull_t __attribute__ ((no_implicit_truncation));
typedef long time_l_t __attribute__ ((no_implicit_truncation));
typedef unsigned long time_ul_t __attribute__ ((no_implicit_truncation));
typedef int time_i_t __attribute__ ((no_implicit_truncation));
typedef unsigned int time_ui_t __attribute__ ((no_implicit_truncation));

time_ll_t tll;
time_ull_t tull;
volatile time_ll_t vtll;
volatile time_ull_t vtull;
time_l_t tl;
time_ul_t tul;
time_i_t ti;
time_ui_t tui;
signed char sc;
int i;
unsigned int ui;
long l;
unsigned long ul;
long long ll;
unsigned long long ull;
float f;
double d;

void fi (int);
void fui (unsigned int);
void ftll (time_ll_t);

void
t0 ()
{
  i = tll; /* { dg-warning "conversion" } */
  i = tull; /* { dg-warning "conversion" } */
  ui = tll; /* { dg-warning "conversion" } */
  ui = tull; /* { dg-warning "conversion" } */
  i = vtll; /* { dg-warning "conversion" } */
  i = vtull; /* { dg-warning "conversion" } */
  ui = vtll; /* { dg-warning "conversion" } */
  ui = vtull; /* { dg-warning "conversion" } */
  i = tll + 1LL; /* { dg-warning "conversion" } */
  i = tull + 1LL; /* { dg-warning "conversion" } */
  ui = tll + 1LL; /* { dg-warning "conversion" } */
  ui = tull + 1LL; /* { dg-warning "conversion" } */
  i = vtll + 1LL; /* { dg-warning "conversion" } */
  i = vtull + 1LL; /* { dg-warning "conversion" } */
  ui = vtll + 1LL; /* { dg-warning "conversion" } */
  ui = vtull + 1LL; /* { dg-warning "conversion" } */
  i = 1LL + tll; /* { dg-warning "conversion" } */
  i = 1LL + tull; /* { dg-warning "conversion" } */
  ui = 1LL + tll; /* { dg-warning "conversion" } */
  ui = 1LL + tull; /* { dg-warning "conversion" } */
  fi (tll); /* { dg-warning "conversion" } */
  fi (tull); /* { dg-warning "conversion" } */
  fui (tll); /* { dg-warning "conversion" } */
  fui (tull); /* { dg-warning "conversion" } */
  fi (vtll); /* { dg-warning "conversion" } */
  fi (vtull); /* { dg-warning "conversion" } */
  fui (vtll); /* { dg-warning "conversion" } */
  fui (vtull); /* { dg-warning "conversion" } */
  int j0 = tll; /* { dg-warning "conversion" } */
  int j1 = tull; /* { dg-warning "conversion" } */
  unsigned int j2 = tll; /* { dg-warning "conversion" } */
  unsigned int j3 = tull; /* { dg-warning "conversion" } */
  int d = tll - vtll; /* { dg-warning "conversion" } */
  /* The attribute is preserved through extra layers of typedef.  */
  typedef time_ll_t my_t;
  my_t mtll = 12345;
  i = mtll; /* { dg-warning "conversion" } */
  /* Warnings for widening conversions from non-constants.  */
  tll = i; /* { dg-warning "from narrower" } */
  tll = ui; /* { dg-warning "from narrower" } */
  tull = i; /* { dg-warning "from narrower" } */
  tull = ui; /* { dg-warning "from narrower" } */
  vtll = i; /* { dg-warning "from narrower" } */
  vtll = ui; /* { dg-warning "from narrower" } */
  vtull = i; /* { dg-warning "from narrower" } */
  vtull = ui; /* { dg-warning "from narrower" } */
  ftll (i); /* { dg-warning "from narrower" } */
  ftll (ui); /* { dg-warning "from narrower" } */
  /* Do not warn for widening conversions of one operand to arithmetic
     (for example, it is presumed OK to add an interval in seconds to
     a time, where the interval may be known to be small enough to be
     representable even though the time may not).  */
  tll = tll + i;
  tull -= i;
  vtll *= i;
  vtull = tull / i;
  tll &= ui;
  tll |= ui;
  tll ^= i;
  tll++;
  tll--;
  ++tll;
  --tll;
  /* Do warn for widening conversions in comparisons or conditional
     expressions (where the narrower type is being implicitly used for
     a time, for example).  */
  tll = i ? tll : i; /* { dg-warning "from narrower" } */
  tull = i ? tull : ui; /* { dg-warning "from narrower" } */
  tll = i ? i : tll; /* { dg-warning "from narrower" } */
  tull = i ? ui : tull; /* { dg-warning "from narrower" } */
  i = tll < i; /* { dg-warning "from narrower" } */
  i = i < tll; /* { dg-warning "from narrower" } */
  i = tll <= ui; /* { dg-warning "from narrower" } */
  i = ui <= tll; /* { dg-warning "from narrower" } */
  i = tull > i; /* { dg-warning "from narrower" } */
  i = i > tull; /* { dg-warning "from narrower" } */
  i = tull >= ui; /* { dg-warning "from narrower" } */
  i = ui >= tull; /* { dg-warning "from narrower" } */
  i = tll == i; /* { dg-warning "from narrower" } */
  i = i == tll; /* { dg-warning "from narrower" } */
  i = tll != ui; /* { dg-warning "from narrower" } */
  i = ui != tll; /* { dg-warning "from narrower" } */
}

int t1 () { return tll; } /* { dg-warning "conversion" } */
int t2 () { return tull; } /* { dg-warning "conversion" } */
unsigned int t3 () { return tll; } /* { dg-warning "conversion" } */
unsigned int t4 () { return tull; } /* { dg-warning "conversion" } */

void
t5 ()
{
  /* No warning for converting in-range constants.  */
  i = (time_ll_t) 12345;
  tll = 12345;
  tull = 12345;
  vtll = 12345;
  vtull = 12345;
  tll = i ? tll : 6;
  tull = i ? tull : 5u;
  tll = i ? 4 : tll;
  tull = i ? 3u : tull;
  i = tll < 7;
  i = 7 < tll;
  i = tll <= 50u;
  i = 50u <= tll;
  i = tull > 30;
  i = 30 > tull;
  i = tull >= 10u;
  i = 10u >= tull;
  i = tll == 123;
  i = 123 == tll;
  i = tll != 234u;
  i = 234u != tll;
}

void
t6 ()
{
  /* The attribute is preserved by usual arithmetic conversions.  */
  i = ti + (1LL << 32); /* { dg-warning "conversion" } */
  i = (1LL << 32) + ti; /* { dg-warning "conversion" } */
  sc = tl + l; /* { dg-warning "conversion" } */
  sc = tl + ul; /* { dg-warning "conversion" } */
  sc = tul + l; /* { dg-warning "conversion" } */
  sc = tul + ul; /* { dg-warning "conversion" } */
  sc = l + tl; /* { dg-warning "conversion" } */
  sc = ul + tl; /* { dg-warning "conversion" } */
  sc = l + tul; /* { dg-warning "conversion" } */
  sc = ul + tul; /* { dg-warning "conversion" } */
  sc = tl + i; /* { dg-warning "conversion" } */
  sc = tl + ui; /* { dg-warning "conversion" } */
  sc = tul + i; /* { dg-warning "conversion" } */
  sc = tul + ui; /* { dg-warning "conversion" } */
  sc = i + tl; /* { dg-warning "conversion" } */
  sc = ui + tl; /* { dg-warning "conversion" } */
  sc = i + tul; /* { dg-warning "conversion" } */
  sc = ui + tul; /* { dg-warning "conversion" } */
  sc = ti + i; /* { dg-warning "conversion" } */
  sc = ti + ui; /* { dg-warning "conversion" } */
  sc = tui + i; /* { dg-warning "conversion" } */
  sc = tui + ui; /* { dg-warning "conversion" } */
  sc = i + ti; /* { dg-warning "conversion" } */
  sc = ui + ti; /* { dg-warning "conversion" } */
  sc = i + tui; /* { dg-warning "conversion" } */
  sc = ui + tui; /* { dg-warning "conversion" } */
}

void
t7 ()
{
  /* The attribute is lost in mixed integer / floating-point arithmetic.  */
  float f = tll + d;
  i = tll + d;
  __typeof__ (tll + d) dx = i;
}

void
t8 ()
{
  /* Conversions to bool and use in if conditions do not warn.  */
  bool b = tll;
  if (tll)
    (void) tll;
  /* Explicit casts do not warn.  */
  i = (int) tll;
  /* Explicit casts remove the attribute, so a subsequent implicit narrowing
     conversion does not warn.  */
  i = (long long) tll;
}

/* Types with and without the attribute are compatible and the attribute
   appears on the composite type.  */
long long tll2;
extern time_ll_t tll2;
time_ll_t tll3;
extern long long tll3;

void
t9 ()
{
  i = tll2; /* { dg-warning "conversion" } */
  i = tll3; /* { dg-warning "conversion" } */
}
