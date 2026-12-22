! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Check that type renaming via module use is properly handled.

module first
  implicit none
  type t
    integer, pointer :: x(:)
  end type t
  !$omp declare mapper(t :: v) map(v, v%x)
end module

module second
  implicit none
  type t
    integer, pointer :: y(:)
    integer, pointer :: z(:)
  end type t
  !$omp declare mapper(t :: v) map(v, v%y, v%z)
end module

subroutine sub2
 use first, t1 => t
 use second, t2 => t
 implicit none
  type(t1) :: var
  type(t2) :: var2

  allocate(var%x(1:20))
  allocate(var2%y(1:3), var2%z(5))
  var%x = 9
  var2%y = 1
  var2%z = 43

  !$omp target map(tofrom: var)
  block
    var%x = 4
  end block

  !$omp target map(tofrom: var2)
  block
    var2%y = 3
    var2%z = 7
  end block
end

call sub2
end

! It is somewhat unclear why there is a runtime_implicit and whether that
! makes sense, but the mapper works as otherwise the original dump would be just:
!    #pragma omp target map(tofrom:var)
!    #pragma omp target map(tofrom:var2)

! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:var\\) map\\(tofrom:\\*\\(integer\\(kind=4\\)\\\[0:\\\] \\*\\) var.x.data \\\[len: D\\.\[0-9\]+ \\* 4\\\] \\\[runtime_implicit\\\]\\) map\\(to:var.x \\\[pointer set, len: (?:36|64)\\\]\\) map\\(attach_detach:\\(integer\\(kind=4\\)\\\[0:\\\] \\*\\) var.x.data \\\[bias: 0\\\]\\)" "original" } }

! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:var2\\) map\\(tofrom:\\*\\(integer\\(kind=4\\)\\\[0:\\\] \\*\\) var2.y.data \\\[len: D\\.\[0-9\]+ \\* 4\\\] \\\[runtime_implicit\\\]\\) map\\(to:var2.y \\\[pointer set, len: (?:36|64)\\\]\\) map\\(attach_detach:\\(integer\\(kind=4\\)\\\[0:\\\] \\*\\) var2.y.data \\\[bias: 0\\\]\\) map\\(tofrom:\\*\\(integer\\(kind=4\\)\\\[0:\\\] \\*\\) var2.z.data \\\[len: D\\.\[0-9\]+ \\* 4\\\] \\\[runtime_implicit\\\]\\) map\\(to:var2.z \\\[pointer set, len: (?:36|64)\\\]\\) map\\(attach_detach:\\(integer\\(kind=4\\)\\\[0:\\\] \\*\\) var2.z.data \\\[bias: 0\\\]\\)" "original" } }
