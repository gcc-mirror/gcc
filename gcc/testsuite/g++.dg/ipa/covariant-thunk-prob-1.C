// { dg-do compile { target c++11 } }
// { dg-options "-O2 -fdump-tree-fixup_cfg3-details-blocks" }

struct A
{
  int a;
  virtual ~A () {}
};

struct B
{
  int b;
  virtual B *clone () = 0;
};

struct C : A, B
{
  int c;
  C *clone () override;
};

extern C *make_c ();

C *
C::clone ()
{
  return make_c ();
}

// { dg-final { scan-tree-dump-times "!= 0B" 2 "fixup_cfg3" } }
// { dg-final { scan-tree-dump-not "Invalid sum" "fixup_cfg3" } }
