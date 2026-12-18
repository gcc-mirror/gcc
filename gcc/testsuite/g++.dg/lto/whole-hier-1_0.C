/* { dg-lto-do link } */
/* { dg-lto-options {{ -O2 -flto -std=c++17 -fcomplete-class-hierarchy -fdump-ipa-inline }} } */

struct Base {
   virtual void foo();
};

/* Should have been final, but is not.  */
struct Desc : Base {
  void foo () override;
};

volatile int vr;

Desc *gdp;

void Base::foo ()
{
  vr = 1;
}

void Desc::foo ()
{
  vr = 2;
}

void call [[gnu::noinline]] (Desc *d)
{
  d->foo();
}

void intermediary [[gnu::noipa]] ()
{
  call (gdp);
}


int main (int argc, char *argv[])
{
  gdp = new Desc;
  intermediary ();

  if (vr != 2)
    __builtin_abort ();

  delete gdp;
  return 0;
}


// { dg-final { scan-wpa-ipa-dump-not "indirect polymorphic callsite" "inline" } }
