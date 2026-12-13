// P4451R2 - Early Adoption of an Always-Enforced Label
// { dg-do compile { target c++26 } }
// { dg-options "-fcontract-evaluation-semantic=observe -fdump-tree-gimple" }
// { dg-final { scan-tree-dump-times "__tu_has_violation \\\(\[^)]*, 3\\\)" 9 "gimple" } }

namespace std::contracts::controls { inline constexpr const int &enforced = 42; }
namespace scc = std::contracts::controls;

int
foo (int x)
  pre <std::contracts::controls::enforced> (x > 42)
  post <scc::enforced> (r : r < -42)
{
  using namespace std::contracts::controls;
  contract_assert <enforced> (x != 0);
  return -x;
}

template <int N>
int
bar (int x)
  pre <std::contracts::controls::enforced> (x > N)
  post <scc::enforced> (r : r < -N)
{
  using namespace std::contracts::controls;
  contract_assert <enforced> (x != 0);
  return -x;
}

int
baz (int x)
{
  return bar <42> (x);
}

namespace N
{
  using namespace std::contracts::controls;
  int
  qux (int x)
    pre <enforced> (x > 42)
    post <enforced> (r : r < -42)
  {
    contract_assert <enforced> (x != 0);
    return -x;
  }
}
