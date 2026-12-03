# Compiler support policy for gFTL, checked at configure time.
#
# The three version constants below are the only lines to edit when the
# support window moves.  Policy: README.md "Supported compilers".

# gfortran older than this cannot implement documented behavior (v2 copies
# of Set/Map/Deque).  Configure fails.
set (GFTL_GFORTRAN_KNOWN_BAD_BELOW 13)
# gfortran older than this is outside the support window.  Configure warns.
set (GFTL_GFORTRAN_WINDOW_MIN 14)
# ifx releases are numbered by year; older years are outside the window.
set (GFTL_IFX_WINDOW_MIN_YEAR 2024)

option (GFTL_ALLOW_UNSUPPORTED_COMPILER
  "Downgrade known-bad and dropped compiler errors to warnings" OFF)

function (gftl_check_compiler_support)
  if (NOT CMAKE_Fortran_COMPILER_ID)
    return ()
  endif ()

  set (id "${CMAKE_Fortran_COMPILER_ID}")
  set (version "${CMAKE_Fortran_COMPILER_VERSION}")
  if (GFTL_ALLOW_UNSUPPORTED_COMPILER)
    set (override_hint "Continuing because GFTL_ALLOW_UNSUPPORTED_COMPILER is ON; tests and containers may fail or misbehave.")
  else ()
    set (override_hint "To configure anyway, set -DGFTL_ALLOW_UNSUPPORTED_COMPILER=ON; tests and containers may then fail or misbehave.")
  endif ()

  if (id STREQUAL "GNU")
    if (version VERSION_LESS ${GFTL_GFORTRAN_KNOWN_BAD_BELOW})
      set (msg "gFTL requires gfortran ${GFTL_GFORTRAN_KNOWN_BAD_BELOW} or newer; found ${version}. Older gfortran miscompiles the v2 container copies (for example test_array_function_result fails). ${override_hint}")
      if (GFTL_ALLOW_UNSUPPORTED_COMPILER)
        message (WARNING "${msg}")
      else ()
        message (FATAL_ERROR "${msg}")
      endif ()
    elseif (version VERSION_LESS ${GFTL_GFORTRAN_WINDOW_MIN})
      message (WARNING "gfortran ${version} is outside gFTL's support window (gfortran ${GFTL_GFORTRAN_WINDOW_MIN} and newer) and will be dropped in the next release.")
    endif ()

  elseif (id STREQUAL "Intel")
    # Classic ifort; ifx reports IntelLLVM.
    set (msg "ifort is no longer supported by gFTL; use ifx. ${override_hint}")
    if (GFTL_ALLOW_UNSUPPORTED_COMPILER)
      message (WARNING "${msg}")
    else ()
      message (FATAL_ERROR "${msg}")
    endif ()

  elseif (id STREQUAL "IntelLLVM")
    if (version VERSION_LESS ${GFTL_IFX_WINDOW_MIN_YEAR})
      message (WARNING "ifx ${version} is outside gFTL's support window (ifx ${GFTL_IFX_WINDOW_MIN_YEAR} and newer) and will be dropped in the next release.")
    endif ()
  endif ()
endfunction ()
