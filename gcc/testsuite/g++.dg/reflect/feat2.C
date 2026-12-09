// { dg-do compile { target c++26 } }
// Test feature test macros.

#include <version>

#ifndef __cpp_lib_reflection
#  error "__cpp_lib_reflection"
#elif __cpp_lib_reflection != 202603
#  error "__cpp_lib_reflection != 202603"
#endif

#ifndef __cpp_lib_define_static
#  error "__cpp_lib_define_static"
#elif __cpp_lib_define_static != 202506
#  error "__cpp_lib_define_static != 202506"
#endif
