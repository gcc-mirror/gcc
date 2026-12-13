// { dg-do compile { target c++20 } }
// { dg-additional-options -fcontracts }

// Three things that were wrongly parsed as part of the trailing return type.
template <class T> auto f1 (T x) -> int(*)()
  requires (true)		// OK
{ return nullptr; }
auto f2 (int x) -> int(*)()
  override			// { dg-error "outside a class" }
{ return nullptr; }
constexpr auto f3 (int x) -> int(*)()
  pre (x == 42)			// { dg-error "contract predicate" }
{ return nullptr; }
constexpr auto x = f3(24);	// { dg-message "expansion" }
constexpr auto f4 (int x) -> auto (*) () -> int
  pre (x > 42)			// { dg-error "contract predicate" }
{ return nullptr; }
constexpr auto ok4 = f4 (43);	// { dg-bogus "expansion" }
constexpr auto bad4 = f4 (0);	// { dg-message "expansion" }

// And the first two of these were silently ignored.
int (*p)() override;		// { dg-error "non-function" }
int (*q)() pre (1 > 2);		// { dg-error "non-function" }
int (*r)() requires (true);	// { dg-error "non-function" }

// These should still work
struct B2 {
  virtual auto g2 () -> int (*) () = 0;
  virtual ~B2 ();
};
struct D2 : B2 {
  auto g2 () -> int (*) () override;
  virtual auto h2 () -> int (*) () final;
};
constexpr int (f) (int x)
  pre (x > 0) { return x; }	// { dg-error "contract predicate" }
constexpr int i = f(0)		// { dg-message "expansion" }
