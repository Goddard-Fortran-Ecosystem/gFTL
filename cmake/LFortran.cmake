# Compiler specific flags for LFortran

set(cpp "--cpp")

# --separate-compilation emits object code for modules into .o files instead of
# leaving module .o files empty for whole-program .mod compilation (required for
# static libraries and external procedures calling module procedures).
# --realloc-lhs-arrays enables Fortran 2003 automatic array reallocation on assignment.
set(CMAKE_Fortran_FLAGS_DEBUG "-O0 -g")
set(CMAKE_Fortran_FLAGS_RELEASE "-O3")
set(CMAKE_Fortran_FLAGS "${cpp} --no-style-suggestions --separate-compilation --realloc-lhs-arrays")
