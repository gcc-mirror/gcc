/* { dg-do compile } */

/* Invalid iterators in map, to and from clauses: the same checks as for
   depend in depend-iterator-2.c.  After the error, the clause used to be
   kept and crashed the compiler in compute_omp_iterator_count.  */

#define N 8
#define K 3

void
f1 (int **x)
{
  #pragma omp target enter data map(iterator(const int i=0:N), to: x[i][:K]) /* { dg-error "const qualified" } */
  /* { dg-error "must contain at least one 'map' clause" "" { target *-*-* } .-1 } */
}

void
f2 (int **x)
{
  #pragma omp target enter data map(iterator(float i=0:N), to: x[i][:K]) /* { dg-error "iterator 'i' has neither integral nor pointer type" } */
  /* { dg-error "array subscript is not an integer|invalid types" "" { target *-*-* } .-1 } */
  /* { dg-error "must contain at least one 'map' clause" "" { target *-*-* } .-2 } */
}

void
f3 (int **x)
{
  #pragma omp target enter data map(iterator(i=0:N, j=i:N), to: x[j][:K]) /* { dg-error "begin expression refers to outer iterator 'i'" } */
  /* { dg-error "must contain at least one 'map' clause" "" { target *-*-* } .-1 } */
}

void
f4 (int **x)
{
  #pragma omp target enter data map(iterator(i=0:N, j=0:i), to: x[j][:K]) /* { dg-error "end expression refers to outer iterator 'i'" } */
  /* { dg-error "must contain at least one 'map' clause" "" { target *-*-* } .-1 } */
}

void
f5 (int **x)
{
  #pragma omp target enter data map(iterator(i=0:N, j=0:N:i), to: x[j][:K]) /* { dg-error "step expression refers to outer iterator 'i'" } */
  /* { dg-error "must contain at least one 'map' clause" "" { target *-*-* } .-1 } */
}

void
f6 (int **x)
{
  #pragma omp target enter data map(iterator(i=0:N, i=0:N), to: x[i][:K]) /* { dg-error "redeclaration of" } */
}

void
f7 (int **x)
{
  #pragma omp target enter data map(iterator(i=0:N:0), to: x[i][:K]) /* { dg-error "iterator 'i' has zero step" } */
  /* { dg-error "must contain at least one 'map' clause" "" { target *-*-* } .-1 } */
}

void
f8 (int **x)
{
  #pragma omp target update to(iterator(const int i=0:N): x[i][:K]) /* { dg-error "const qualified" } */
  /* { dg-error "must contain at least one 'from' or 'to' clauses" "" { target *-*-* } .-1 } */
}

void
f9 (int **x)
{
  #pragma omp target update from(iterator(i=0:N:0): x[i][:K]) /* { dg-error "iterator 'i' has zero step" } */
  /* { dg-error "must contain at least one 'from' or 'to' clauses" "" { target *-*-* } .-1 } */
}

void
f10 (int **x)
{
  #pragma omp target map(iterator(i=0:N, j=i:N), to: x[j][:K]) /* { dg-error "begin expression refers to outer iterator 'i'" } */
  ;
}
