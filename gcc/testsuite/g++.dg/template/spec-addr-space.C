// { dg-do compile { target { i?86-*-* x86_64-*-* } } }

template <class T>
int f (T __seg_gs *p) { return *p; } // { dg-note "candidate 1: 'template<class T> int f.__seg_gs T\*." }
				     // { dg-note "template argument deduction/substitution failed:" "" { target *-*-* } .-1 }

__seg_fs int *a;
int main() { f(a); } // { dg-error "no matching" }
// { dg-note "types .__seg_gs T. and .__seg_fs int. have incompatible cv-qualifiers" "" { target *-*-* } .-1 }
// { dg-note "1 candidate" "" { target *-*-* } .-2 }
