// { dg-do compile { target c++29 } }
// { dg-options "-Wunused-label" }

void
foo (int x)
{
 a: b: c:				// { dg-warning "label 'b' defined but not used" }
  for (int i = 0; i < 32; ++i)		// { dg-warning "label 'c' defined but not used" "" { target *-*-* } .-1 }
   b: c: d:				// { dg-warning "label 'c' defined but not used" }
    for (int j = 0; j < 32; ++j)	// { dg-warning "label 'd' defined but not used" "" { target *-*-* } .-1 }
     d: e:				// { dg-warning "label 'e' defined but not used" }
      switch (x)
	{
	case 0: break a;
	case 1: continue a;
	case 2: break b;
	case 3: continue b;
	case 4: break d;
	}
 a: b: c:				// { dg-warning "label 'b' defined but not used" }
  for (int i = 0; i < 32; ++i)		// { dg-warning "label 'c' defined but not used" "" { target *-*-* } .-1 }
   b: c: d:				// { dg-warning "label 'c' defined but not used" }
    for (int j = 0; j < 32; ++j)	// { dg-warning "label 'd' defined but not used" "" { target *-*-* } .-1 }
     d: e:				// { dg-warning "label 'e' defined but not used" }
      switch (x)
	{
	case 0: break a;
	case 1: continue a;
	case 2: break b;
	case 3: continue b;
	case 4: break d;
	}
}

template <typename T>
void
bar (T x)
{
 a: b: c:				// { dg-warning "label 'b' defined but not used" }
  for (T i = 0; i < 32; ++i)		// { dg-warning "label 'c' defined but not used" "" { target *-*-* } .-1 }
   b: c: d:				// { dg-warning "label 'c' defined but not used" }
    for (T j = 0; j < 32; ++j)		// { dg-warning "label 'd' defined but not used" "" { target *-*-* } .-1 }
     d: e:				// { dg-warning "label 'e' defined but not used" }
      switch (x)
	{
	case 0: break a;
	case 1: continue a;
	case 2: break b;
	case 3: continue b;
	case 4: break d;
	}
 a: b: c:				// { dg-warning "label 'b' defined but not used" }
  for (T i = 0; i < 32; ++i)		// { dg-warning "label 'c' defined but not used" "" { target *-*-* } .-1 }
   b: c: d:				// { dg-warning "label 'c' defined but not used" }
    for (T j = 0; j < 32; ++j)		// { dg-warning "label 'd' defined but not used" "" { target *-*-* } .-1 }
     d: e:				// { dg-warning "label 'e' defined but not used" }
      switch (x)
	{
	case 0: break a;
	case 1: continue a;
	case 2: break b;
	case 3: continue b;
	case 4: break d;
	}
}

void
baz (int x)
{
  bar (x);
}
