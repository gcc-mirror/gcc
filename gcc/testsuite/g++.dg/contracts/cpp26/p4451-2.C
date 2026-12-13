// P4451R2 - Early Adoption of an Always-Enforced Label
// { dg-do compile { target c++26 } }
// { dg-options "-fcontract-evaluation-semantic=enforce" }

int enforced;
namespace std {
  inline namespace inlone {
    inline namespace inltwo {
      namespace contracts {
	inline namespace inlthree {
	  inline namespace inlfour {
	    namespace controls {
	      inline namespace inlfive {
		inline constexpr int enforced = 42;
	      }
	    }
	  }
	}
      }
    }
  }
}
void f1 () pre <enforced> (true);		// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
void f2 () pre <std::contracts::controls::enforced> (true);
void f2 () pre <std::contracts::controls::enforced> (true);
void f2 () pre <std::contracts::controls::enforced> (true);
namespace scl = std::contracts::controls;
void f3 () pre <scl::enforced> (true);
void
f4 ()
{
  using std::contracts::controls::enforced;
  contract_assert<enforced>(true);
}
constexpr auto term1 = std::contracts::controls::enforced;
void f5 () pre <term1> (true);			// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
constexpr auto term2 () { return std::contracts::controls::enforced; }
void f6 () pre <term2 ()> (true);		// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
						// { dg-error "expected '>' before '\\\(' token" "" { target *-*-* } .-1 }
int f7 (int enforced) post <enforced> (r: true);// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
template <auto &enforced>
void f8 () pre <enforced> (true);		// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
namespace my::std::contracts::controls {
  inline constexpr int enforced = 0;
}
namespace my {
  void f9 () pre <std::contracts::controls::enforced> (true);	// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
}
namespace contracts {
  namespace controls {
    inline constexpr int enforced = 0;
  }
}
void f10 () pre <contracts::controls::enforced> (true);	// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
namespace N {
  template <typename T>
  inline constexpr T enforced = 0;
}
void f11 () pre <N::enforced <int>> (true);	// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
namespace M {
  template <int N>
  inline constexpr int enforced = N;
}
void f12 () pre <M::enforced <42>> (true);	// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
template <typename T>
void f13 () pre <N::enforced <T>> (true);	// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
template <int N>
void f14 () pre <M::enforced <N>> (true);	// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
void f15 () pre <std::contracts::controls::enforced> (true);	// { dg-message "previous contract here" }
void f15 () pre <scl::enforced> (true);
void f15 () pre (true);				// { dg-error "mismatched contract assertion control specifier in declaration" }
void f16 () pre (true);				// { dg-message "previous contract here" }
void f16 () pre (true);
void f16 () pre <scl::enforced> (true);		// { dg-error "mismatched contract assertion control specifier in declaration" }
namespace O {
  using std::contracts::controls::enforced;
  void f17 () post <enforced> (true);
}
void f18 ()
{
  using std::contracts::controls::enforced;
  contract_assert <enforced> (true);
}
void f19 (int x)
  pre <std::contracts::controls::enforced> ([x] { return true; } ())
{
  contract_assert <std::contracts::controls::enforced> ([x] { return x > 0; } ());
}
void f20 () pre <undeclared> (true);		// { dg-error "'undeclared' has not been declared" }
void f21 () pre <std::contracts::controls::enforce> (true);	// { dg-error "'std::inlone::inltwo::contracts::inlthree::inlfour::controls::enforce' has not been declared" }
void f22 ()
{
  contract_assert <undeclared> (true);		// { dg-error "'undeclared' has not been declared" }
}
struct S {};
void f23 () pre <~S> (true);			// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
namespace P {
  struct pre {};
  auto f24 (int x) -> int pre <std::contracts::controls::enforced> (x > 0);
}
namespace Q {
  using pre = int;
  auto f25 () -> pre pre <std::contracts::controls::enforced> (true);
}
namespace R {
  template <typename T>
  struct pre {};
  auto f26 () -> const pre <int> (*) (int);
}
template <int enforced>
void f27 () pre <enforced> (true);		// { dg-error "assertion control specifier does not denote 'std::contracts::controls::enforced'" }
namespace T {
  namespace A { inline constexpr int enforced = 1; }	// { dg-message "candidate .: 'constexpr const int T::A::enforced'" }
  namespace B { inline constexpr int enforced = 2; }	// { dg-message "candidate .: 'constexpr const int T::B::enforced'" }
  using namespace A;
  using namespace B;
  void f28 () pre <enforced> (true);		// { dg-error "reference to 'enforced' is ambiguous" }
  void f29 () pre <X::enforced> (true);		// { dg-error "'X' has not been declared" }
  template <typename T> struct pre {};
  struct S {};
  auto f30 () -> const pre <S> (*) (int);
  auto f31 () -> int pre <operator alignas (int (*) (int x)) int> (true);
// { dg-error "'operator int' has not been declared" "" { target *-*-* } .-1 }
}
namespace U {
  struct pre { int i; };
  auto f32 () -> unsigned pre (true);
  auto f33 () -> const pre (*) (int);
  auto f34 () -> auto (*) () -> pre { return nullptr; }
  auto f35 () -> auto (*) () -> auto (*) () -> pre pre (true) { return nullptr; }
  auto f36 () -> auto (*) () -> int pre::* { return nullptr; }
}
namespace V {
  template <typename T>
  struct pre { int i; };
  auto f37 () -> long pre <std::contracts::controls::enforced> (true);
  auto f38 () -> auto (*) () -> pre <int> { return nullptr; }
  auto f39 () -> auto (*) () -> auto (*) () -> pre <int> pre <std::contracts::controls::enforced> (true) { return nullptr; }
  auto f40 () -> auto (*) () -> auto (*) () -> int pre <int>::* pre <std::contracts::controls::enforced> (true) { return nullptr; }
#ifdef __cpp_impl_reflection
  auto f41 () -> int pre <[: 1 > 0 ? ^^std::contracts::controls : ^^std :]::enforced> (true);
#endif
}
void f42 () pre <std::contracts::controls::template enforced> (true);	// { dg-error "'std::inlone::inltwo::contracts::inlthree::inlfour::controls::inlfive::enforced' is not a template" }
int r;
auto f43 () -> int * pre <std::contracts::controls::enforced> (true)
{
  auto l = [] () -> int & post <std::contracts::controls::enforced> (r : true)
  { return r; };
  return nullptr;
}
