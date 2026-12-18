// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }

void
foo ()
{
  int S = 0;
  typedef struct { int a; } S;	// { dg-error "redeclared as different kind of entity" }
  struct S {};
}
