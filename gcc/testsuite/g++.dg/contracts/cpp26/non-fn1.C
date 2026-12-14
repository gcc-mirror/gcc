// Contracts on declarations of non-function type are ill-formed.
// { dg-do compile }
// { dg-additional-options "-fcontracts" }

typedef int G() pre (1 > 2);			// { dg-error "contract on typedef" }
void g1 (int p() pre (1 > 2));			// { dg-error "contract on parameter" }
int main ()
{
  try {} catch (void cf() pre (1 > 2)) {}	// { dg-error "contract on parameter" }
}
