// PR c++/129699
// A system-header declaration of strtoll without noexcept,
// together with a libstdc++ declaration with noexcept,
// must not cause deduction to fail.

// { dg-do compile { target c++26 } }

#include "extern-c-pr129699.h"

typedef __SIZE_TYPE__ size_t_;

namespace gnu
{
  extern "C" long long int
    (strtoll)(const char * __restrict, char ** __restrict, int) noexcept;
  using ::strtoll;
}

namespace std_like
{
  using ::gnu::strtoll;
}

template<typename _TRet, typename _Ret = _TRet, typename _CharT,
	 typename... _Base>
  _Ret
  stoa (_TRet (*__convf) (const _CharT*, _CharT**, _Base...),
	const char*, const _CharT*, size_t_*, _Base...);

long long
f (const char *s)
{
  return stoa (&std_like::strtoll, "stoll", s, 0, 10);
}
