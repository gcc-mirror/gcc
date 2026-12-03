// P3568R4 - break label; and continue label;
// { dg-do compile }
// { dg-options "" }

void
foo (int x)
{
  d:;
  void *p = &&d;
  if (x == 1)
    p = &&a;			// { dg-error "reference to an ambiguous label 'a'" "" { target c++29 } }
  if (x == 4)
    p = && a;
  a: b: c:			// { dg-message "definition of the first label" "" { target c++29 } }
  c:				// { dg-error "duplicate label 'c'" "" { target c++26_down } }
  b:				// { dg-error "duplicate label 'b'" "" { target c++26_down } }
  a:;				// { dg-error "duplicate label 'a'" "" { target c++26_down } }
				// { dg-message "definition of the second label" "" { target c++29 } .-1 }
  if (x == 2)
    p = &&a;			// { dg-error "reference to an ambiguous label 'a'" "" { target c++29 } }
  if (x == 3)
    p = &&b;			// { dg-error "reference to an ambiguous label 'b'" "" { target c++29 } }
  if (x == 5)
    p = &&a;			// { dg-error "reference to an ambiguous label 'a'" "" { target c++29 } }
  x += 100;
  if (p != &&d && x < 200)
    goto *p;
}
