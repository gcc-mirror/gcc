// { dg-do compile { target c++23 } }
#include <concepts>
#include <generator>
#include <iterator>
#include <ranges>

std::generator<int> foo();
using Iter = std::ranges::iterator_t<decltype(foo())>;
static_assert(std::same_as<typename Iter::iterator_concept, std::input_iterator_tag>);
