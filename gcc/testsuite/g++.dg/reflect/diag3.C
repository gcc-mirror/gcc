// { dg-do compile { target c++26 } }
// Test that we suggest adding "constexpr" (where allowed).

auto foo = ^^int;  // { dg-error ".foo. uses a consteval-only value" }
// { dg-message "add .constexpr." "" { target *-*-* } .-1 }
constinit auto foo_ = ^^int; // { dg-error ".foo_. uses a consteval-only value" }
// { dg-message "add .constexpr." "" { target *-*-* } .-1 }
constexpr auto foo__ = ^^int;
thread_local auto tfoo = ^^int;  // { dg-error ".tfoo. uses a consteval-only value" }
// { dg-message "add .constexpr." "" { target *-*-* } .-1 }
thread_local constinit auto tfoo_ = ^^int; // { dg-error ".tfoo_. uses a consteval-only value" }
// { dg-message "add .constexpr." "" { target *-*-* } .-1 }
thread_local constexpr auto tfoo__ = ^^int;

void
f ()
{
  auto ref = ^^int;  // { dg-error ".ref. uses a consteval-only value" }
// { dg-message "add .constexpr." "" { target *-*-* } .-1 }
  constexpr auto ref_ = ^^int;
  static auto sref = ^^int;  // { dg-error ".sref. uses a consteval-only value" }
// { dg-message "add .constexpr." "" { target *-*-* } .-1 }
  static auto constinit sref_ = ^^int; // { dg-error ".sref_. uses a consteval-only value" }
// { dg-message "add .constexpr." "" { target *-*-* } .-1 }
  static auto constexpr sref__ = ^^int;
  thread_local auto tref = ^^int; // { dg-error ".tref. uses a consteval-only value" }
// { dg-message "add .constexpr." "" { target *-*-* } .-1 }
  thread_local constinit auto tref_ = ^^int; // { dg-error ".tref_. uses a consteval-only value" }
// { dg-message "add .constexpr." "" { target *-*-* } .-1 }
  thread_local constexpr auto tref__ = ^^int;
}
