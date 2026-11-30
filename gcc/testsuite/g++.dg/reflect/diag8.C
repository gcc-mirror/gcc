// PR c++/128540
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

template<auto ns>
void f ()
{
  namespace j = [:ns:];	// { dg-message "previous declaration .namespace j = \\\[: ns :\\\];." }
  int j = 0;  // { dg-error ".int j. redeclared as different kind of entity" }
}

template<auto ns>
void f2 ()
{
  namespace j = [:ns:];
  namespace k = j;  // { dg-message "previous declaration .namespace k = \\\[: ns :\\\];." }
  int k = 0;  // { dg-error ".int k. redeclared as different kind of entity" }
}
