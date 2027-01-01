// Copyright (C) 2020-2027 Free Software Foundation, Inc.
//
// This file is part of the GNU ISO C++ Library.  This library is free
// software; you can redistribute it and/or modify it under the
// terms of the GNU General Public License as published by the
// Free Software Foundation; either version 3, or (at your option)
// any later version.

// This library is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.

// You should have received a copy of the GNU General Public License along
// with this library; see the file COPYING3.  If not see
// <http://www.gnu.org/licenses/>.

// { dg-do run { target c++20 } }
// { dg-require-gthreads "" }
// { dg-additional-options "-pthread" { target pthread } }
// { dg-add-options libatomic }

#include <semaphore>
#include <chrono>
#include <thread>
#include <atomic>
#include <initializer_list>
#include <testsuite_hooks.h>

void test01()
{
  using namespace std::chrono_literals;
  std::counting_semaphore<10> s(2);
  s.acquire();

  auto const dur = 250ms;
  {
    auto const at = std::chrono::system_clock::now() + dur;
    auto const t0 = std::chrono::steady_clock::now();
    VERIFY( s.try_acquire_until(at) );
    auto const diff = std::chrono::steady_clock::now() - t0;
    VERIFY( diff < dur );
  }

  {
    // Set the base time T0 first, so that even if there's a delay before the
    // deadline AT is computed, it won't shrink the measured DIFF to the point
    // of making it seem shorter than the required wait DURation.
    auto const t0 = std::chrono::steady_clock::now();
    auto const at = std::chrono::system_clock::now() + dur;
    VERIFY( !s.try_acquire_until(at) );
    auto const diff = std::chrono::steady_clock::now() - t0;
    VERIFY( diff >= dur );
  }
}

void test02()
{
  using namespace std::chrono_literals;
  std::binary_semaphore s(1);
  std::atomic<int> a(0), b(0);
  std::thread t([&] {
    a.wait(0);
    auto const dur = 250ms;
    {
      auto const at = std::chrono::system_clock::now() + dur;
      VERIFY( !s.try_acquire_until(at) );

      b++;
      b.notify_one();
    }

    a.wait(1);
    {
      auto const at = std::chrono::system_clock::now() + dur;
      VERIFY( s.try_acquire_until(at) );
    }
    b++;
    b.notify_one();
  });
  t.detach();

  s.acquire();
  a++;
  a.notify_one();
  b.wait(0);
  s.release();
  a++;
  a.notify_one();

  b.wait(1);
}

// Prove semaphore doesn't suffer from PR116586
template <typename Clock>
void
test_absolute(std::chrono::nanoseconds offset)
{
  std::binary_semaphore sem(1);
  std::chrono::time_point<Clock> tp(offset);
  VERIFY(sem.try_acquire_until(tp));
  VERIFY(!sem.try_acquire_until(tp));
}

int main()
{
  test01();
  test02();
  using namespace std::chrono;
  for (const nanoseconds offset : {
      // tv_sec == 0, tv_nsec == 0
      nanoseconds{0},
      // tv_sec == 0, tv_nsec < 0
      nanoseconds{-10ms},
      // tv_sec < 0
      nanoseconds{-10s}
    }) {
    test_absolute<std::chrono::system_clock>(offset);
    test_absolute<std::chrono::steady_clock>(offset);
  }
}
