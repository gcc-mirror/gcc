// { dg-do compile { target c++17 } }
// { dg-require-effective-target pstl_backend }
// { dg-add-options pstl }
// { dg-add-options no_pch }

// The TBB headers use non-reserved names (because they're not part of the
// implementation) so we need to include them before the macro definitions
// in names.cc:
#if __has_include(<tbb/tbb.h>)
# define TBB_SUPPRESS_DEPRECATED_MESSAGES 1
# include <tbb/tbb.h>
#endif
// Now we can define the macros to poison uses of non-reserved names:
#include "names.cc"
// names.cc and badnames.cc both define __used
#undef __used
#include "badnames.cc"
// The PSTL headers are not currently clean for these names:
#undef identity
#undef maximum
#undef minimum
// And finally, include all the headers that have PSTL content:
#include <execution>
#include <algorithm>
#include <memory>
#include <numeric>
