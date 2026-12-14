// See the comment in badnames.cc for why we restrict the target.
// { dg-do compile { target { c++17 && x86_64-*-linux* } } }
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
#define oneapi not a reserved name
#define dpl not a reserved name
#define MapValue not a reserved name
#define get_impl not a reserved name
#define ret_type not a reserved name
#define holder not a reserved name
#define tuplewrapper not a reserved name
#define make_tuplewrapper not a reserved name
#define make_tuplewrapper_functor not a reserved name
#define make_inner_tuple_functor not a reserved name
#define map_tuple_impl not a reserved name
#define map_tuple not a reserved name
#define map_tuplewrapper not a reserved name
#include "names.cc"
// names.cc and badnames.cc both define __used
#undef __used
#include "badnames.cc"
// The PSTL headers are not currently clean for these names:
#undef identity
#undef maximum
#undef minimum
// And finally, include all the headers that have PSTL content.
// In practice, everything except <execution> was already included via
// bits/stdc++.h which was included in names.cc. But including <execution>
// pulls in all the PSTL code in pstl/glue_algorithm_impl.h etc. which is
// what we want to test here.
#include <execution>
#include <algorithm>
#include <memory>
#include <numeric>
