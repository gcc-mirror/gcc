! { dg-do compile }

! Check whether 'declare mapper( type :: var )' is handled for valid
! and invalid input.

! OpenMP is unfortunately unclear about what a "type" is such that
! both declaration-type-spec and type-spec are possible.

! GCC supports either to be friendlier to the user. The TYPE(...) variant
! might be closer to the wording in the spec.
!
! However, the TYPE-less version seems to be what's intended in the
! specification and which is used by the example document. This runs
! in the Fortran standard as "type-spec" - and only permits enum and intrinsic
! types besides derived-type names. - enum/enumeration type + intrinsic is
! also explicitly disallowed by the spec.

! AI generated testcase follows ...
!
! * * *
!
! Compiler testsuite for OpenMP declare_mapper / declare mapper type syntax
! Standard targets: Fortran 2023 (ISO/IEC 1539-1:2023) + OpenMP 6.1
!
! Covers:
!   - Fortran 2023 R703 (declaration-type-spec, including TYPE(...), CLASS(...),
!     CLASS(*), TYPE(*), TYPEOF(...), CLASSOF(...))
!   - Fortran 2023 R702 (type-spec without TYPE(...): intrinsic, derived,
!     parameterized derived, enum, and enumeration types)
!   - Type parameters (intrinsic kind/len and PDT kind/len)

module mapper_type_variants_m
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none

  ! 1. Non-parameterized derived type
  type :: vec_t
    integer :: n = 0
    real(real64), allocatable :: data(:)
  end type vec_t

  ! 2. Parameterized derived type (PDT) with KIND and LEN type parameters
  type :: pvec_t(k, n)
    integer, kind :: k = real64
    integer, len :: n
    real(kind=k) :: vals(n)
  end type pvec_t

  ! 3. Abstract derived type
  type, abstract :: abs_t
    integer :: id = 0
  end type abs_t

  ! 4. Fortran 2023 interoperable named enum type (enum-type-spec)
! FIXME: 'enum' with enum-type-name not yet supported
!  enum, bind(c) :: status_e
!    enumerator :: ok = 0, err = 1
!  end enum

  ! 5. Fortran 2023 native enumeration type (enumeration-type-spec)
! FIXME: enumeration type not yet supported.
!  enumeration type :: color_t
!    enumerator :: red, green, blue
!  end enumeration type color_t

  ! Reference object for Fortran 2023 TYPEOF / CLASSOF
  type(vec_t) :: sample_vec

  ! ============================================================================
  ! A. R703 declaration-type-spec with TYPE(...) / CLASS(...) / TYPEOF / CLASSOF
  ! ============================================================================

  ! Derived type (R703: TYPE(derived-type-spec))
  !$omp declare_mapper(m_r703_dt : type(vec_t) :: v) map(tofrom: v, v%data)          ! VALID: non-intrinsic, non-abstract derived type in R703 TYPE(...) form

  ! Parameterized derived type with positional type parameters (R703)
  ! OPENMP 6.1 explicitly disallows parameterized-derived types!
  !$omp declare_mapper(m_r703_pdt_pos : type(pvec_t(real64, 10)) :: v) map(tofrom: v%vals) ! VALID: concrete PDT with explicit kind and len parameters
  ! { dg-error "!.OMP DECLARE MAPPER with a parameterized derived type" "" { target *-*-* } .-1 }


  ! Parameterized derived type with keyword type parameters (R703)
  !$omp declare_mapper(m_r703_pdt_kw : type(pvec_t(k=real64, n=10)) :: v) map(tofrom: v%vals) ! VALID: concrete PDT with keyword kind and len parameters
  ! { dg-error "!.OMP DECLARE MAPPER with a parameterized derived type" "" { target *-*-* } .-1 }

  ! Abstract derived type (R703: TYPE(derived-type-spec))
  !$omp declare_mapper(m_r703_abs : type(abs_t) :: v) map(tofrom: v%id)              ! INVALID: abstract type is forbidden (and TYPE(abstract) is invalid in Fortran)
  ! { dg-error "!.OMP DECLARE MAPPER with CLASS or ABSTRACT type" "" { target *-*-* } .-1 }

  ! Fortran 2023 enum type (R703: TYPE(enum-type-spec))
  ! AI is wrong. The line below is INVALID as 6.x disallows enum types.
  !$omp declare_mapper(m_r703_enum : type(status_e) :: v) map(tofrom: v)             ! INVALID - despite AI claiming: VALID: non-intrinsic, non-abstract Fortran 2023 enum type in R703 TYPE(...) form
  ! { dg-error "Derived type 'status_e' at .1. is being used before it is defined" "" { target *-*-* } .-1 }

  ! Fortran 2023 enumeration type (R703: TYPE(enumeration-type-spec))
  ! AI is wrong. The line below is INVALID as 6.x also disallows enumeration types.
  !$omp declare_mapper(m_r703_enum_t : type(color_t) :: v) map(tofrom: v)            ! INVALID - despite AI claiming: VALID: non-intrinsic, non-abstract Fortran 2023 enumeration type in R703 TYPE(...) form
  ! { dg-error "Derived type 'color_t' at .1. is being used before it is defined" "" { target *-*-* } .-1 }

  ! Intrinsic type wrapped in TYPE(...) (R703: TYPE(intrinsic-type-spec))
  !$omp declare_mapper(m_r703_int : type(integer) :: v) map(tofrom: v)               ! INVALID: intrinsic type is forbidden in declare_mapper
  ! { dg-error "!.OMP DECLARE MAPPER with non-derived type" "" { target *-*-* } .-1 }

  !$omp declare_mapper(m_r703_real_k : type(real(kind=real64)) :: v) map(tofrom: v)  ! INVALID: intrinsic type with kind parameter is forbidden in declare_mapper
  ! { dg-error "!.OMP DECLARE MAPPER with non-derived type" "" { target *-*-* } .-1 }
  !$omp declare_mapper(m_r703_char_l : type(character(len=16)) :: v) map(tofrom: v)  ! INVALID: intrinsic character type with len parameter is forbidden in declare_mapper
  ! { dg-error "!.OMP DECLARE MAPPER with non-derived type" "" { target *-*-* } .-1 }

  ! Polymorphic CLASS(...) / unlimited polymorphic / assumed-type (R703)
  !$omp declare_mapper(m_r703_class_abs : class(abs_t) :: v) map(tofrom: v%id)       ! INVALID: abstract type is forbidden in declare_mapper
  ! { dg-error "!.OMP DECLARE MAPPER with CLASS or ABSTRACT type" "" { target *-*-* } .-1 }
  !$omp declare_mapper(m_r703_class_star : class(*) :: v) map(tofrom: v)             ! INVALID: CLASS(*) is explicitly forbidden in OpenMP type-name list (5.2+ / 6.1)
  ! { dg-error "!.OMP DECLARE MAPPER with CLASS or ABSTRACT type" "" { target *-*-* } .-1 }
  !$omp declare_mapper(m_r703_type_star : type(*) :: v) map(tofrom: v)               ! INVALID: TYPE(*) is explicitly forbidden in OpenMP type-name list (6.0 / 6.1)
  ! { dg-error "!.OMP DECLARE MAPPER with non-derived type" "" { target *-*-* } .-1 }

  ! Fortran 2023 TYPEOF / CLASSOF (R703)
  !$omp declare_mapper(m_r703_typeof : typeof(sample_vec) :: v) map(tofrom: v, v%data) ! VALID: Fortran 2023 R703 typeof resolves to concrete non-intrinsic type(vec_t)
  ! { dg-bogus "Expected either a derived-type name at .1. or a mapper identifier, a colon, and a derived-type name" "" { xfail *-*-* } .-1 }
  ! TODO: TYPEOF not yet supported.

  !$omp declare_mapper(m_r703_classof : classof(sample_vec) :: v) map(tofrom: v, v%data) ! INVALID/UNSUPPORTED if polymorphic mappers are disallowed; valid R703 syntax for non-abstract declared type
  ! TODO: Syntax not yet supported, hence different error message:
  ! { dg-error "Expected either a derived-type name at .1. or a mapper identifier, a colon, and a derived-type name" "" { target *-*-* } .-2 }

  !$omp declare mapper(q : type(integer(kind=99)) :: v) map(v)  ! { dg-error "Kind 99 not supported for type INTEGER" }


  ! ============================================================================
  ! B. R702 type-spec WITHOUT TYPE(...) (bare intrinsic / derived / enum names)
  ! ============================================================================

  ! Bare derived type (R702: derived-type-spec without TYPE(...))
  !$omp declare_mapper(m_r702_dt : vec_t :: v) map(tofrom: v, v%data)                ! Intended to be VALID - despite AI's: INVALID: missing TYPE(...) wrapper required by R703 (OpenMP 5.2-6.1); accepted by some compilers for OpenMP 5.0 Examples compatibility

  ! Bare parameterized derived type (R702: derived-type-spec with type params, without TYPE(...))
  !$omp declare_mapper(m_r702_pdt : pvec_t(real64, 10) :: v) map(tofrom: v%vals)     ! INVALID because parameterized type - not because of: INVALID: missing TYPE(...) wrapper required by R703 (OpenMP 5.2-6.1)
  ! { dg-error "!.OMP DECLARE MAPPER with a parameterized derived type" "" { target *-*-* } .-1 }

  ! Bare abstract derived type (R702)
  !$omp declare_mapper(m_r702_abs : abs_t :: v) map(tofrom: v%id)                    ! INVALID: missing TYPE(...) wrapper AND abstract type is forbidden
  ! { dg-error "Derived type 'abs_t' at .1. may not be ABSTRACT" "" { target *-*-* } .-1 }

  ! Bare Fortran 2023 enum type (R702: enum-type-spec without TYPE(...))
  !$omp declare_mapper(m_r702_enum : status_e :: v) map(tofrom: v)                   ! INVALID: missing TYPE(...) wrapper required by R703 (OpenMP 5.2-6.1)
  ! { dg-error "Expected either a derived-type name at .1. or a mapper identifier, a colon, and a derived-type name" "" { target *-*-* } .-1 }
  ! FIXME: invalid but not yet implemented, cf. above.

  ! Bare Fortran 2023 enumeration type (R702: enumeration-type-spec without TYPE(...))
  !$omp declare_mapper(m_r702_enum_t : color_t :: v) map(tofrom: v)                  ! INVALID: missing TYPE(...) wrapper required by R703 (OpenMP 5.2-6.1)
  ! { dg-error "Expected either a derived-type name at .1. or a mapper identifier, a colon, and a derived-type name" "" { target *-*-* } .-1 }
  ! FIXME: invalid but not yet implemented, cf. above.

  ! Bare intrinsic types with and without type parameters (R702: intrinsic-type-spec)
  !$omp declare_mapper(m_r702_int : integer :: v) map(tofrom: v)                     ! INVALID: intrinsic type is forbidden in declare_mapper
  ! { dg-error "!.OMP DECLARE MAPPER with non-derived type" "" { target *-*-* } .-1 }
  !$omp declare_mapper(m_r702_real_k : real(kind=real64) :: v) map(tofrom: v)        ! INVALID: intrinsic type with kind parameter is forbidden in declare_mapper
  ! { dg-error "!.OMP DECLARE MAPPER with non-derived type" "" { target *-*-* } .-1 }
  !$omp declare_mapper(m_r702_char_l : character(len=16) :: v) map(tofrom: v)        ! INVALID: intrinsic character type with len parameter is forbidden in declare_mapper
  ! { dg-error "!.OMP DECLARE MAPPER with non-derived type" "" { target *-*-* } .-1 }
end module mapper_type_variants_m
