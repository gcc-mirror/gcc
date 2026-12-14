// virt-specifiers after non-trailing-return declarators of
// functions returning function pointers are valid; on declarations of
// non-function types they are ill-formed.
// { dg-do compile { target c++11 } }

struct B {
  virtual ~B ();
  virtual int (*g ())() = 0;
  virtual int (*h ())() = 0;
};
struct D : B {
  int (*g ())() override;			// OK
  virtual int (*h ())() final;			// OK
};
/* Accepted silently before; some error is required, but the wording
   isn't pinned.  */
int (*f ())() override;			// { dg-error "outside a class" }

typedef int F() override;			// { dg-error "virt-specifier on typedef" }
void g1 (int p() override);			// { dg-error "virt-specifier on parameter" }
int main ()
{
  try {} catch (void cf() override) {}		// { dg-error "virt-specifier on parameter" }
}
