// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }
// Test std::meta::is_{,nothrow_}applicable_type and std::meta::apply_result.

#include <meta>

consteval
{
  int x = 0;
  try
    {
      is_applicable_type (^^x, ^^x);
      throw 1;
    }
  catch (std::meta::exception &)
    {
    }
  try
    {
      is_nothrow_applicable_type (^^x, ^^x);
      throw 2;
    }
  catch (std::meta::exception &)
    {
    }
  try
    {
      apply_result (^^x, ^^x);
      throw 3;
    }
  catch (std::meta::exception &)
    {
    }
}
