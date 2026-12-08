!---------------------------------------------------------------------------
! This file is external to the pfunit library and is used to represent
! information that cannot be determined at run-time.   In particular,
! Fortran lacks reflection/introspection and therefore cannot automatically
! collect user-defined test suites.
!
!
! Typical usage is for the user to compile this file while leaving it in the
! pFUnit installation directory.    Use "-D<_TEST_SUITES>" to specify a file
! that contains the list of test_suites to be builtlinked and executed.
!
!
! For serial runs, the user links with the FUnit library, while for parallel
! runs the user links with FUnit _and_ pFUnit.
!---------------------------------------------------------------------------

module loader
   use FUnit, only: TestSuite
   implicit none

   ! shortcut: explicit abstract interface avoids LFortran `--implicit-interface` bug on `type(TestSuite), external :: s`
   abstract interface
      function pf_suite_interface() result(s)
         import TestSuite
         type (TestSuite) :: s
      end function pf_suite_interface
   end interface

contains

   subroutine load_tests(suite)

#define ADDULE_TEST_SUITE(m,s) use m, only: s
#define ADD_TEST_SUITE(s) ! do nothing
#include _TEST_SUITES
#undef ADDULE_TEST_SUITE
#undef ADD_TEST_SUITE

      type (TestSuite), intent(inout) :: suite

#define ADDULE_TEST_SUITE(m,s) ! do nothing
#define ADD_TEST_SUITE(s) procedure(pf_suite_interface) :: s
#  include _TEST_SUITES
#undef ADD_TEST_SUITE
#undef ADDULE_TEST_SUITE

#define ADD_TEST_SUITE(s) call suite%addTest(s())
#define ADDULE_TEST_SUITE(m,s) call suite%addTest(s())
#  include _TEST_SUITES
#undef ADD_TEST_SUITE
#undef ADDULE_TEST_SUITE

   end subroutine load_tests

end module loader

program main
   use FUnit, only : stub
   use loader
#ifdef PFUNIT_EXTRA_USE
      ! Use external code for whatever suite-wide fixture is in use.
      use PFUNIT_EXTRA_USE
#endif
   implicit none

   procedure(), pointer :: extra_initialize
   procedure(), pointer :: extra_finalize

#ifdef PFUNIT_EXTRA_INITIALIZE
#  ifndef PFUNIT_EXTRA_USE
   external :: PFUNIT_EXTRA_INITIALIZE
#  endif
   extra_initialize => PFUNIT_EXTRA_INITIALIZE
#else
   extra_initialize => stub
#endif

#ifdef PFUNIT_EXTRA_FINALIZE
#  ifndef PFUNIT_EXTRA_USE
   external :: PFUNIT_EXTRA_FINALIZE
#  endif
   extra_finalize => PFUNIT_EXTRA_FINALIZE
#else
   extra_finalize => stub
#endif

   call funit_main(load_tests, extra_initialize, extra_finalize)

end program main
