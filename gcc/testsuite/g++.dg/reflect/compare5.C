// { dg-do compile { target c++26 } }
// Test splicing of explicit object member functions.

struct Y {
    int g(this Y const&, int, int);
};
static_assert(&Y::g == &[:^^Y::g:]);
