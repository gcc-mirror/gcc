// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// members_of must still report an unnamed enumeration whose enumerator is
// redeclared by a using-declaration.
// { dg-do compile { target c++26 } }

#include <meta>

namespace N {
  enum { E0 };
  using N::E0;				// not reflection-transparent
}
namespace Nref {
  enum { E0 };
}

template <std::meta::info ns>
constexpr int
count_types ()
{
  int n = 0;
  for (auto m : std::meta::members_of (ns, std::meta::access_context::current ()))
    if (std::meta::is_type (m))
      ++n;
  return n;
}

static_assert (count_types <^^N> () == count_types <^^Nref> ());
