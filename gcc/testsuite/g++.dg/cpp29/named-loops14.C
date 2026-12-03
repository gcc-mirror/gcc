// P3568R4 - break label; and continue label;
// { dg-do compile }
// { dg-options "" }

void
foo (int x)
{
 l1:
  while (true)
    switch (x)
      {
      case 0:
	return;
	break l1;	// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
      }
}

#if __cplusplus >= 201103L
template <bool B>
void
bar (int x)
{
 l1:
  while (true)
    switch (x)
      {
      case 0:
	if constexpr (B) // { dg-warning "'if constexpr' only available with" "" { target { c++11 && c++14_down } } }
	  return;
	break l1;	// { dg-warning "'break' statement with an identifier only available with" "" { target { c++11 && c++26_down } } }
      }
}

void
baz (int x)
{
  bar <true> (x);
}
#endif
