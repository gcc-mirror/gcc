/* { dg-do compile { target { i?86-*-* x86_64-*-* } } } */
/* This test is derived from Clang test
   clang/test/SemaCXX/address-space-conversion.cpp.  It works on any platform
   where there are two disjoint address spaces, but requires specific porting
   to each.  */

#if defined(__x86_64__) || defined(__i386__)
# define AS1 __seg_fs
# define AS2 __seg_gs
#else
# error "port me!  by adding two defines for two disjoint addr spaces"
#endif

// This test checks for the various conversions and casting operations
// with address-space-qualified pointers.

struct A { virtual ~A() {} };
struct B : A { };

typedef void *void_ptr;
typedef void AS1 *void_ptr_1;
typedef void AS2 *void_ptr_2;

typedef int *int_ptr;
typedef int AS1 *int_ptr_1;
typedef int AS2 *int_ptr_2;

typedef A *A_ptr;
typedef A AS1 *A_ptr_1;
typedef A AS2 *A_ptr_2;

typedef B *B_ptr;
typedef B AS1 *B_ptr_1;
typedef B AS2 *B_ptr_2;

void test_const_cast(int_ptr ip, int_ptr_1 ip1, int_ptr_2 ip2,
                     A_ptr ap, A_ptr_1 ap1, A_ptr_2 ap2,
                     const int *cip,
                     const int AS1 *cip1) {
  // Cannot use const_cast to cast between address spaces, add an
  // address space, or remove an address space.
  (void)const_cast<int_ptr>(ip1); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<int_ptr>(ip2); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<int_ptr_1>(ip); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<int_ptr_1>(ip2); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<int_ptr_2>(ip); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<int_ptr_2>(ip1); // { dg-error "invalid 'const_cast'" }

  (void)const_cast<A_ptr>(ap1); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<A_ptr>(ap2); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<A_ptr_1>(ap); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<A_ptr_1>(ap2); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<A_ptr_2>(ap); // { dg-error "invalid 'const_cast'" }
  (void)const_cast<A_ptr_2>(ap1); // { dg-error "invalid 'const_cast'" }

  // It's acceptable to cast away constness.
  (void)const_cast<int_ptr>(cip);
  (void)const_cast<int_ptr_1>(cip1);
}

void test_static_cast(void_ptr vp, void_ptr_1 vp1, void_ptr_2 vp2,
                      A_ptr ap, A_ptr_1 ap1, A_ptr_2 ap2,
                      B_ptr bp, B_ptr_1 bp1, B_ptr_2 bp2) {
  // Well-formed upcast
  (void)static_cast<A_ptr>(bp);
  (void)static_cast<A_ptr_1>(bp1);
  (void)static_cast<A_ptr_2>(bp2);

  // Well-formed downcast
  (void)static_cast<B_ptr>(ap);
  (void)static_cast<B_ptr_1>(ap1);
  (void)static_cast<B_ptr_2>(ap2);

  // Well-formed cast to/from void
  (void)static_cast<void_ptr>(ap);
  (void)static_cast<void_ptr_1>(ap1);
  (void)static_cast<void_ptr_2>(ap2);
  (void)static_cast<A_ptr>(vp);
  (void)static_cast<A_ptr_1>(vp1);
  (void)static_cast<A_ptr_2>(vp2);

  // Ill-formed upcasts
  (void)static_cast<A_ptr>(bp1); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<A_ptr>(bp2); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<A_ptr_1>(bp); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<A_ptr_1>(bp2); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<A_ptr_2>(bp); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<A_ptr_2>(bp1); // { dg-error "invalid 'static_cast'" }

  // Ill-formed downcasts
  (void)static_cast<B_ptr>(ap1); // { dg-error "casts away qualifiers" }
  (void)static_cast<B_ptr>(ap2); // { dg-error "casts away qualifiers" }
  (void)static_cast<B_ptr_1>(ap); // { dg-error "casts away qualifiers" }
  (void)static_cast<B_ptr_1>(ap2); // { dg-error "casts away qualifiers" }
  (void)static_cast<B_ptr_2>(ap); // { dg-error "casts away qualifiers" }
  (void)static_cast<B_ptr_2>(ap1); // { dg-error "casts away qualifiers" }

  // Ill-formed cast to/from void
  (void)static_cast<void_ptr>(ap1); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<void_ptr>(ap2); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<void_ptr_1>(ap); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<void_ptr_1>(ap2); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<void_ptr_2>(ap); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<void_ptr_2>(ap1); // { dg-error "invalid 'static_cast'" }
  (void)static_cast<A_ptr>(vp1); // { dg-error "casts away qualifiers" }
  (void)static_cast<A_ptr>(vp2); // { dg-error "casts away qualifiers" }
  (void)static_cast<A_ptr_1>(vp); // { dg-error "casts away qualifiers" }
  (void)static_cast<A_ptr_1>(vp2); // { dg-error "casts away qualifiers" }
  (void)static_cast<A_ptr_2>(vp); // { dg-error "casts away qualifiers" }
  (void)static_cast<A_ptr_2>(vp1); // { dg-error "casts away qualifiers" }
}

void test_dynamic_cast(A_ptr ap, A_ptr_1 ap1, A_ptr_2 ap2,
                       B_ptr bp, B_ptr_1 bp1, B_ptr_2 bp2) {
  // Well-formed upcast
  (void)dynamic_cast<A_ptr>(bp);
  (void)dynamic_cast<A_ptr_1>(bp1);
  (void)dynamic_cast<A_ptr_2>(bp2);

  // Well-formed downcast
  (void)dynamic_cast<B_ptr>(ap);
  (void)dynamic_cast<B_ptr_1>(ap1);
  (void)dynamic_cast<B_ptr_2>(ap2);

  // Ill-formed upcasts
  /* XXX: "casts away constness"?!  There's no const here.  */
  (void)dynamic_cast<A_ptr>(bp1); // { dg-error "casts away constness" }
  (void)dynamic_cast<A_ptr>(bp2); // { dg-error "casts away constness" }
  (void)dynamic_cast<A_ptr_1>(bp); // { dg-error "casts away constness" }
  (void)dynamic_cast<A_ptr_1>(bp2); // { dg-error "casts away constness" }
  (void)dynamic_cast<A_ptr_2>(bp); // { dg-error "casts away constness" }
  (void)dynamic_cast<A_ptr_2>(bp1); // { dg-error "casts away constness" }

  // Ill-formed downcasts
  (void)dynamic_cast<B_ptr>(ap1); // { dg-error "casts away constness" }
  (void)dynamic_cast<B_ptr>(ap2); // { dg-error "casts away constness" }
  (void)dynamic_cast<B_ptr_1>(ap); // { dg-error "casts away constness" }
  (void)dynamic_cast<B_ptr_1>(ap2); // { dg-error "casts away constness" }
  (void)dynamic_cast<B_ptr_2>(ap); // { dg-error "casts away constness" }
  (void)dynamic_cast<B_ptr_2>(ap1); // { dg-error "casts away constness" }
}

void test_reinterpret_cast(void_ptr vp, void_ptr_1 vp1, void_ptr_2 vp2,
                           A_ptr ap, A_ptr_1 ap1, A_ptr_2 ap2,
                           B_ptr bp, B_ptr_1 bp1, B_ptr_2 bp2,
                           const void AS1 * cvp1) {
  // reinterpret_cast can't be used to cast to a different address space unless they are matching (i.e. overlapping).
  (void)reinterpret_cast<A_ptr>(ap1); // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr>(ap2); // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr>(bp);
  (void)reinterpret_cast<A_ptr>(bp1); // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr>(bp2); // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr>(vp);
  (void)reinterpret_cast<A_ptr>(vp1);   // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr>(vp2);   // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr_1>(ap);  // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr_1>(ap2); // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr_1>(bp);  // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr_1>(bp1);
  (void)reinterpret_cast<A_ptr_1>(bp2); // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr_1>(vp);  // { dg-error "casts away qualifiers" }
  (void)reinterpret_cast<A_ptr_1>(vp1);
  (void)reinterpret_cast<A_ptr_1>(vp2); // { dg-error "casts away qualifiers" }

  // ... but don't try to cast away constness!
  (void)reinterpret_cast<A_ptr_2>(cvp1); // { dg-error "casts away qualifiers" }
}

void test_cstyle_cast(void_ptr vp, void_ptr_1 vp1, void_ptr_2 vp2,
                      A_ptr ap, A_ptr_1 ap1, A_ptr_2 ap2,
                      B_ptr bp, B_ptr_1 bp1, B_ptr_2 bp2,
                      const void AS1 *cvp1) {
  // C-style casts are the wild west of casts.
  (void)(A_ptr)(ap1); // { dg-warning "from disjoint" }
  (void)(A_ptr)(ap2); // { dg-warning "from disjoint" }
  (void)(A_ptr)(bp);
  (void)(A_ptr)(bp1); // { dg-warning "from disjoint" }
  (void)(A_ptr)(bp2); // { dg-warning "from disjoint" }
  (void)(A_ptr)(vp);
  (void)(A_ptr)(vp1); // { dg-warning "from disjoint" }
  (void)(A_ptr)(vp2); // { dg-warning "from disjoint" }
  (void)(A_ptr_1)(ap); // { dg-warning "from disjoint" }
  (void)(A_ptr_1)(ap2); // { dg-warning "from disjoint" }
  (void)(A_ptr_1)(bp); // { dg-warning "from disjoint" }
  (void)(A_ptr_1)(bp1);
  (void)(A_ptr_1)(bp2); // { dg-warning "from disjoint" }
  (void)(A_ptr_1)(vp); // { dg-warning "from disjoint" }
  (void)(A_ptr_1)(vp1);
  (void)(A_ptr_1)(vp2); // { dg-warning "from disjoint" }
  (void)(A_ptr_2)(cvp1); // { dg-warning "from disjoint" }
}

void test_implicit_conversion(void_ptr vp, void_ptr_1 vp1, void_ptr_2 vp2,
                              A_ptr ap, A_ptr_1 ap1, A_ptr_2 ap2,
                              B_ptr bp, B_ptr_1 bp1, B_ptr_2 bp2) {
  // Well-formed conversions
  void_ptr vpA = ap;
  void_ptr_1 vp_1A = ap1;
  void_ptr_2 vp_2A = ap2;
  A_ptr ap_A = bp;
  A_ptr_1 ap_A1 = bp1;
  A_ptr_2 ap_A2 = bp2;

  // Ill-formed conversions
  void_ptr vpB = ap1; // { dg-error "invalid conversion" }
  void_ptr_1 vp_1B = ap2; // { dg-error "invalid conversion" }
  A_ptr ap_B = bp1; // { dg-error "invalid conversion" }
  A_ptr_1 ap_B1 = bp2; // { dg-error "invalid conversion" }
}
