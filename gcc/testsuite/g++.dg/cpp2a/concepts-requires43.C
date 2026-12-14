// requires-clauses after non-trailing-return declarators of functions
// returning function pointers are valid; on declarations of non-function
// types they are ill-formed.
// { dg-do compile { target c++20 } }

template <class T>
int (*f (T x))() requires (true); // OK
template <class T>
struct S {
  int (*g ())() requires (true); // OK
};

int (*p)() requires (true); // { dg-error "requires-clause on declaration of non-function type" }
typedef int F() requires (true); // { dg-error "requires-clause on typedef" }

void h (int q() requires (true)); // { dg-error "requires-clause on parameter" }
int main ()
{
  try {} catch (void cf() requires (true)) {} // { dg-error "requires-clause on parameter" }
}
