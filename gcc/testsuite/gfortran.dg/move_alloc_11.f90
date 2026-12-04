!{ dg-do compile }
!{ dg-additional-options "-fcoarray=single" }

! General error checking for move_alloc parameter list.

integer, allocatable :: i, o
integer :: st, s2
character(30) :: e, e2
integer(1) :: st1
character(len=30,kind=4) :: e4
integer :: c_stat[*]
character(30) :: c_errmsg[*]

  call move_alloc(i, o, STAT=st)
  call move_alloc(i, o, STAT=st, STAT=s2) !{ dg-error "Keyword 'stat' at \\(1\\) has already appeared in the current argument list" }
  call move_alloc(i, o, STAT=e) !{ dg-error "'stat' argument of 'move_alloc' intrinsic at \\(1\\) must be INTEGER" }
  call move_alloc(i, o, STAT=[st, s2]) !{ dg-error "'stat' argument of 'move_alloc' intrinsic at \\(1\\) must be a scalar" }
  call move_alloc(i, o, STAT=.TRUE.) !{ dg-error "'stat' argument of 'move_alloc' intrinsic at \\(1\\) must be INTEGER" }
  call move_alloc(i, o, STAT=st1) !{ dg-error "'stat' argument of 'move_alloc' intrinsic at \\(1\\) must have a decimal exponent range of at least four" }
  call move_alloc(i, o, STAT=(st)) !{ dg-error "'stat' argument of 'move_alloc' intrinsic at \\(1\\) must be a variable" }
  call move_alloc(i, o, STAT=c_stat[1]) !{ dg-error "'stat' argument of 'move_alloc' intrinsic at \\(1\\) shall not be coindexed" }

  call move_alloc(i, o, STAT=st, ERRMSG=e)
  call move_alloc(i, o, ERRMSG=e)
  call move_alloc(i, o, ERRMSG=e, ERRMSG=e2) !{ dg-error "Keyword 'errmsg' at \\(1\\) has already appeared in the current argument list" }
  call move_alloc(i, o, ERRMSG=st) !{ dg-error "'errmsg' argument of 'move_alloc' intrinsic at \\(1\\) must be CHARACTER" }
  call move_alloc(i, o, ERRMSG=.TRUE.) !{ dg-error "'errmsg' argument of 'move_alloc' intrinsic at \\(1\\) must be CHARACTER" }
  call move_alloc(i, o, ERRMSG=e4) !{ dg-error "'errmsg' argument of 'move_alloc' intrinsic at \\(1\\) must be of kind 1" }
  call move_alloc(i, o, ERRMSG=(e)) !{ dg-error "'errmsg' argument of 'move_alloc' intrinsic at \\(1\\) must be a variable" }
  call move_alloc(i, o, ERRMSG=c_errmsg[1]) !{ dg-error "'errmsg' argument of 'move_alloc' intrinsic at \\(1\\) shall not be coindexed" }

end
