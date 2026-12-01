// PR c++/129115
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

template<typename T> int f (typename [: ^^T :]);
template<typename T> int f (typename [: ^^T :]);
int a = f<int>(1);

template<typename T> int g (T *, typename [: ^^T :]) = delete;
template<typename T> int g (T *, int);
int b = g<int>(nullptr, 1);

template<typename T> int h (typename [: ^^T :]);
template<typename T> int h (typename [: ^^T* :]);
int c = h<int>(1);
int c2 = h<int>(&a);

template<typename T> int i (typename [: ^^T :]) = delete;
template<typename T> int i (int);
int d = i<int>(1);  // { dg-error "ambiguous" }

template<typename T> int j (typename [: ^^T :]);
template<typename U> int j (typename [: ^^U :]);
int e = j<int>(1);
