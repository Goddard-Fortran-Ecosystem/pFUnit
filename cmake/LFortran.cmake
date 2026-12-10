# Compiler specific flags for LFortran

set(cpp "--cpp")

# --separate-compilation emits object code for modules into .o files instead of
# leaving module .o files empty for whole-program .mod compilation (required for
# static libraries and external procedures calling module procedures).
# --realloc-lhs-arrays enables Fortran 2003 automatic array reallocation on assignment.
# --print-leading-space emits the standard Fortran leading blank on list-directed
# output (omitted under LFortran's default --std=lf; required by XmlPrinter).
# --implicit-interface: LFortran rejects implicit interfaces by default, whereas
# pFUnit relies on them for procedure() hooks (extra_initialize/extra_finalize in
# FUnit.F90, funit_main.F90, pFUnit.F90, pfunit_main.F90) and link-time external
# calls in include/driver.F90 (funit_main and ADD_TEST_SUITE).
set(CMAKE_Fortran_FLAGS_DEBUG "-O0 -g")
set(CMAKE_Fortran_FLAGS_RELEASE "-O3")
set(CMAKE_Fortran_FLAGS "${cpp} --no-style-suggestions --separate-compilation --realloc-lhs-arrays --print-leading-space --implicit-interface")
