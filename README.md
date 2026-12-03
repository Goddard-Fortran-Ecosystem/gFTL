[![License](https://img.shields.io/badge/License-Apache%202.0-blue.svg)](https://opensource.org/licenses/Apache-2.0)

This package generates containers (Vector, Set, Map, ...) with Fortran interfaces.   It is essentially a brute force analog of C++ STL.

# v2.0 is coming

Starting with the current release, new containers and changed
interfaces are available through the gftl-v2 library.  When v2.0 is
ultimately released, these will become the default, and users that
want to stick with the original interfaces will need to choose
gftl-v1.

## New containers:

* deque
* queue
* stack
* ordered-map
* pair (now a proper container unto itself)
* ptr (to allow proper semantics)

## Other new capabilities:

Preliminary work on algorithms analog.  Currently this is limited
to `find`, `find_if`, and `find_if_not`.  More to come.

## Changes

The changes to the interfaces in 2.0 are generally to improve aligment
with C++ STL.  In particular, interfaces that can throw exceptions in
STL now have an extra "rc" argument that Fortran users should check.
The intent is to provide better documentation in this iteration as
well, with preliminary interface documenation to be found in
`./include/v2/vector.md` and `./include/v2/map.md`.  (Contributions
and corrections very much welcomed on this front!)




# The problem

Fortran only provides one type of container: *array*.  While Fortran
arrays are exemplary for their intended purpose such as numerical
algorithms, they are poorly suited in many other contexts.  Arrays
can be thought of as a particular case of a "container" that holds
multiple entities.  As a container, arrays are well suited for random
access to a fixed number of objects.  (Yes, Fortran arrays are
technically dynamic, but "growing" an array involves multiple steps.)


Many other languages provide additional types of containers that
commonly arise in many contexts.  E.g., a vector (C++ STL) or List
(Java) are _growable_ containers of objects that automatically resize
when required to add a new object.  Another example is that of Map
which allows stores objects as key-value pairs, thereby allowing
retrieval of an object by providing it's key.


# The solution

This package, gFTL, provides a mechanism to easily create robust
containers and associated iterators which can be used within Fortran
applications.  The primary methods are intended to be as close to
their C++ STL analogs as possible.  We have found that these
containers are a powerful productivity multiplier for certain types of
software development, and hope that others find them to be just as useful.

Currently, the following three types of containers are provided.
* Vector (list)
* Set
* Map  (associated array)

Contributions of additional containers are very much welcomed.

## Initial developers

* Tom Clune
* Doron Feldman

# Prerequisites

* CMake 3.0
* GNU m4 (must be in path as "gm4" or "m4")

# Supported compilers

The compiler policy is shared by the Goddard Fortran Ecosystem; the
canonical text will be the GFE repository's `COMPILER_SUPPORT.md`.
Raising the minimum compiler version is a change to the platform policy,
not to the gFTL API, and is made in a minor release.

| Compiler | Tested (in CI) | Supported (in the window, not in CI) | Best effort |
|---|---|---|---|
| gfortran | 14, 15, 16 (Linux, macOS; Windows with 15) | | 13 (warns at configure) |
| Intel ifx | 2025.3 (Linux and Windows) | the other releases of the 3 most recent years (2024, 2025, 2026) | older releases |
| LLVM flang | 23 (Linux and macOS) | | older releases |
| NAG | | used internally only, so there is no window | |
| NVHPC | | | build only in CI (beta) |

* *Tested*: a failure is a bug and blocks a release.
* *Supported*: a failure is a bug we will work on.
* *Best effort*: it may work and fixes that do not complicate the code
  are welcome, but a failure is not a bug.
* The window is the 3 most recent gfortran majors and the 3 most recent
  yearly ifx releases.
* Dropping a compiler takes two releases: the first release that sees a
  version outside the window warns at configure time, the next one makes
  configure fail.  Use `-DGFTL_ALLOW_UNSUPPORTED_COMPILER=ON` to
  configure anyway.
* A compiler that cannot implement a documented behavior is *known-bad*
  and is listed below.  Configure fails at once for gfortran, with the
  same override; it does not refuse ifx 2026.1.
* ifort is no longer supported; use ifx.

Known-bad:

* gfortran 12 and older: the v2 containers' copies are wrong
  (`test_array_function_result` fails), so configure fails.
* ifx 2026.1: `test_array_section_assignment` in the v2 copy tests
  segfaults, and `yafyaml_tests` and `pflogger_tests` also fail on
  unmodified gFTL.  Configure does not refuse it.  The Linux CI leg is
  pinned to ifx 2025.3 until this is diagnosed.

NAG: NAG 7.2.41 is known to be safe.  A fix for a reported NAG bug is
awaited; most other recent NAG releases break MAPL3.  That is a
limitation of the internal-testing compiler, not a gFTL support window.

# Related package

It is worth noting that there is a similar package
[FTL](https://github.com/robertrueger/ftl) which may be of interest.
gFTL was developed independently of FTL, but was not open-sourced in
time to claim the cooler name.


## Quick overview of gFTL vs FTL

I expect this section to grow a bit more after the authors of the two
packages have had time to discuss.  It is highly desired that this
section be factually correct.

### Similarities

* Both packages use the preprocessor that is built-in to essentially
  all modern Fortran compilers.

### Differences

* Naming conventions for gFTL are  closer to C++ STL.



# Request support

If you have any questions, please contact:

* Tom Clune  (Tom.Clune@nasa.gov)


