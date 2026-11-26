// { dg-do run { target c++17 } }
// { dg-require-effective-target pstl_backend }
// { dg-add-options pstl }

#include <numeric>
#include <execution>
#include <testsuite_hooks.h>

// A move-only integer
struct Mint
{
  Mint(int i = 0) : val(i) { }

  Mint(Mint&& m) : val(m.val) { m.val = -1; }

  Mint& operator=(Mint&& m)
  {
    val = m.val;
    m.val = -1;
    return *this;
  }

  operator int() const
  {
    VERIFY(val >= 0); // Check we don't read value of a moved-from instance.
    return val;
  }

  friend Mint operator+(const Mint& lhs, const Mint& rhs)
  { return Mint(lhs.val + rhs.val); }

  friend Mint operator+(const Mint& lhs, int rhs)
  { return Mint(lhs.val + rhs); }

  friend Mint operator+(int lhs, const Mint& rhs)
  { return Mint(lhs + rhs.val); }

private:
  int val;
};

void
test_reduce()
{
  const Mint input[]{1, 2, 3};
  Mint m;

  m = std::reduce(input, input+3);
  VERIFY( static_cast<int>(m) == 6 );

  m = std::reduce(input, input+3, Mint(100));
  VERIFY( static_cast<int>(m) == 106 );

  m = std::reduce(input, input+3, Mint(200), std::plus<>{});
  VERIFY( static_cast<int>(m) == 206 );

  m = std::reduce(std::execution::seq, input, input+3);
  VERIFY( static_cast<int>(m) == 6 );

  m = std::reduce(std::execution::seq, input, input+3, Mint(100));
  VERIFY( static_cast<int>(m) == 106 );

  m = std::reduce(std::execution::seq, input, input+3, Mint(200),
		  std::plus<>{});
  VERIFY( static_cast<int>(m) == 206 );

#ifndef _ONEDPL_PAR_BACKEND_OPENMP
  m = std::reduce(std::execution::par, input, input+3);
  VERIFY( static_cast<int>(m) == 6 );

  m = std::reduce(std::execution::par, input, input+3, Mint(100));
  VERIFY( static_cast<int>(m) == 106 );

  m = std::reduce(std::execution::par, input, input+3, Mint(200),
		  std::plus<>{});
  VERIFY( static_cast<int>(m) == 206 );
#endif
}

void
test_transform_reduce()
{
  const Mint a[]{1, 2, 3};
  const Mint b[]{4, 5, 6};
  Mint m;

  // transform_reduce over two ranges with explicit reduce and transform ops.
  m = std::transform_reduce( a, a+3, b, Mint(0),
			    std::plus<>{}, std::plus<>{});
  VERIFY( static_cast<int>(m) == 21 ); // 0 + (1+4) + (2+5) + (3+6)

  // transform_reduce over one range with a unary transform.
  m = std::transform_reduce(a, a+3, Mint(10),
			    std::plus<>{},
			    [](const Mint& x) { return x + x; });
  VERIFY( static_cast<int>(m) == 22 ); // 10 + 2 + 4 + 6

  // transform_reduce over two ranges with explicit reduce and transform ops.
  m = std::transform_reduce(std::execution::seq, a, a+3, b, Mint(0),
				 std::plus<>{}, std::plus<>{});
  VERIFY( static_cast<int>(m) == 21 ); // 0 + (1+4) + (2+5) + (3+6)

  // transform_reduce over one range with a unary transform.
  m = std::transform_reduce(std::execution::seq, a, a+3, Mint(10),
			    std::plus<>{},
			    [](const Mint& x) { return x + x; });
  VERIFY( static_cast<int>(m) == 22 ); // 10 + 2 + 4 + 6

  // transform_reduce over two ranges with explicit reduce and transform ops.
  m = std::transform_reduce(std::execution::par, a, a+3, b, Mint(0),
				 std::plus<>{}, std::plus<>{});
  VERIFY( static_cast<int>(m) == 21 ); // 0 + (1+4) + (2+5) + (3+6)

  // transform_reduce over one range with a unary transform.
  m = std::transform_reduce(std::execution::par, a, a+3, Mint(10),
			    std::plus<>{},
			    [](const Mint& x) { return x + x; });
  VERIFY( static_cast<int>(m) == 22 ); // 10 + 2 + 4 + 6
}

void
test_exclusive_scan()
{
  const int input[]{10, 20, 30};
  int output[3];
  std::exclusive_scan(input, input+3, output, Mint(5), std::plus<>{});
  VERIFY( output[0] == 5 );
  VERIFY( output[1] == 15 );
  VERIFY( output[2] == 35 );

  std::exclusive_scan(std::execution::seq, input, input+3, output, Mint(5),
		      std::plus<>{});
  VERIFY( output[0] == 5 );
  VERIFY( output[1] == 15 );
  VERIFY( output[2] == 35 );

#ifndef _ONEDPL_PAR_BACKEND_TBB
  std::exclusive_scan(std::execution::par, input, input+3, output, Mint(5),
		      std::plus<>{});
  VERIFY( output[0] == 5 );
  VERIFY( output[1] == 15 );
  VERIFY( output[2] == 35 );
#endif
}

void
test_inclusive_scan()
{
  const int input[]{10, 20, 30};
  int output[3];

  // Note: for inclusive_scan the binary op precedes the init value.
  std::inclusive_scan(input, input+3, output, std::plus<>{}, Mint(5));
  VERIFY( output[0] == 15 ); // 5 + 10
  VERIFY( output[1] == 35 ); // 5 + 10 + 20
  VERIFY( output[2] == 65 ); // 5 + 10 + 20 + 30

  std::inclusive_scan(input, input+3, output, std::plus<int>{}, Mint(5));
  VERIFY( output[0] == 15 ); // 5 + 10
  VERIFY( output[1] == 35 ); // 5 + 10 + 20
  VERIFY( output[2] == 65 ); // 5 + 10 + 20 + 30

  std::inclusive_scan(std::execution::seq, input, input+3, output,
		      std::plus<>{}, Mint(5));
  VERIFY( output[0] == 15 ); // 5 + 10
  VERIFY( output[1] == 35 ); // 5 + 10 + 20
  VERIFY( output[2] == 65 ); // 5 + 10 + 20 + 30

  std::inclusive_scan(std::execution::seq, input, input+3, output,
		      std::plus<int>{}, Mint(5));
  VERIFY( output[0] == 15 ); // 5 + 10
  VERIFY( output[1] == 35 ); // 5 + 10 + 20
  VERIFY( output[2] == 65 ); // 5 + 10 + 20 + 30

#ifndef _ONEDPL_PAR_BACKEND_TBB
  std::inclusive_scan(std::execution::par, input, input+3, output,
		      std::plus<>{}, Mint(5));
  VERIFY( output[0] == 15 ); // 5 + 10
  VERIFY( output[1] == 35 ); // 5 + 10 + 20
  VERIFY( output[2] == 65 ); // 5 + 10 + 20 + 30

  std::inclusive_scan(std::execution::par, input, input+3, output,
		      std::plus<int>{}, Mint(5));
  VERIFY( output[0] == 15 ); // 5 + 10
  VERIFY( output[1] == 35 ); // 5 + 10 + 20
  VERIFY( output[2] == 65 ); // 5 + 10 + 20 + 30
#endif
}

void
test_transform_exclusive_scan()
{
  const int input[]{10, 20, 30};
  int output[3];

  std::transform_exclusive_scan(input, input+3, output,
				Mint(5), std::plus<int>{},
				[](int x) { return x * 2; });
  VERIFY( output[0] == 5 );  // 5
  VERIFY( output[1] == 25 ); // 5 + 20
  VERIFY( output[2] == 65 ); // 5 + 20 + 40

  std::transform_exclusive_scan(std::execution::seq, input, input+3, output,
				Mint(5), std::plus<int>{},
				[](int x) { return x * 2; });
  VERIFY( output[0] == 5 );  // 5
  VERIFY( output[1] == 25 ); // 5 + 20
  VERIFY( output[2] == 65 ); // 5 + 20 + 40

#ifndef _ONEDPL_PAR_BACKEND_TBB
  std::transform_exclusive_scan(std::execution::par, input, input+3, output,
				Mint(5), std::plus<int>{},
				[](int x) { return x * 2; });
  VERIFY( output[0] == 5 );  // 5
  VERIFY( output[1] == 25 ); // 5 + 20
  VERIFY( output[2] == 65 ); // 5 + 20 + 40
#endif
}

void
test_transform_inclusive_scan()
{
  const int input[]{10, 20, 30};
  int output[3];

  // Note: for transform_inclusive_scan the init value comes last.
  std::transform_inclusive_scan(input, input+3, output,
				std::plus<int>{}, [](int x) { return x * 2; },
				Mint(5));
  VERIFY( output[0] == 25 );  // 5 + 20
  VERIFY( output[1] == 65 );  // 5 + 20 + 40
  VERIFY( output[2] == 125 ); // 5 + 20 + 40 + 60

  std::transform_inclusive_scan(std::execution::seq, input, input+3, output,
				std::plus<int>{}, [](int x) { return x * 2; },
				Mint(5));
  VERIFY( output[0] == 25 );  // 5 + 20
  VERIFY( output[1] == 65 );  // 5 + 20 + 40
  VERIFY( output[2] == 125 ); // 5 + 20 + 40 + 60

#ifndef _ONEDPL_PAR_BACKEND_TBB
  std::transform_inclusive_scan(std::execution::par, input, input+3, output,
				std::plus<int>{}, [](int x) { return x * 2; },
				Mint(5));
  VERIFY( output[0] == 25 );  // 5 + 20
  VERIFY( output[1] == 65 );  // 5 + 20 + 40
  VERIFY( output[2] == 125 ); // 5 + 20 + 40 + 60
#endif
}

int main()
{
  test_reduce();
  test_transform_reduce();
  test_exclusive_scan();
  test_inclusive_scan();
  test_transform_exclusive_scan();
  test_transform_inclusive_scan();
}
