// { dg-options "-fexec-charset=ISO-8859-1" }
// { dg-do run { target c++20 } }
// { dg-require-effective-target iconv }
// { dg-require-namedlocale "en_US.ISO8859-1" }
// { dg-add-options no_pch }

#include "fill.cc"
