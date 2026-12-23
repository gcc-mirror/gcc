// PR c++/94478 - ICE with defaulted comparison operator.
// { dg-do compile { target c++20 } }

struct B {};
bool operator!=(const B&, const B&) = default; // { dg-error "not a friend" }
bool operator==(const B&, const B&) = default; // { dg-error "not a friend" }
bool operator<=>(const B&, const B&) = default; // { dg-error "not a friend" }
// { dg-error "defaulted 'bool operator<=>\\\(const B\\\&, const B\\\&\\\)' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } .-1 }
