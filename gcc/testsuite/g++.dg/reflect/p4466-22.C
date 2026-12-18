// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// Block-scope exit must not crash while unwinding conflicting declarations
// of the same name.
// { dg-do compile { target c++26 } }

void
foo ()
{
  int S = 0;
  typedef struct { int a; } S;	// { dg-error "redeclared as different kind of entity" }
}
