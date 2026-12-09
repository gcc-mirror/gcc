// PR c++/124575
// { dg-do compile { target c++26 } }

constexpr const decltype(^^::) &r = ^^int;
