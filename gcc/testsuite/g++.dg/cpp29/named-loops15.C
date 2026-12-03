// P3568R4 - break label; and continue label;
// { dg-do compile }
// { dg-options "-Wunused-label" }

void
foo ()
{
 lab:			// { dg-bogus "label 'lab' defined but not used" }
  while (true)
    break lab;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
}

template <int N>
void
bar ()
{
 lab:			// { dg-bogus "label 'lab' defined but not used" }
  while (true)
    break lab;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
}

int
main ()
{
  bar <42> ();
}
