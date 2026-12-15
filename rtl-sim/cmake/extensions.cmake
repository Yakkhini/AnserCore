# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

function(target_sources_ifdef feature target)
  if(${feature})
    target_sources(${target} ${ARGN})
  endif()
endfunction()

function(target_compile_definitions_ifdef feature target)
  if(${feature})
    target_compile_definitions(${target} ${ARGN})
  endif()
endfunction()

function(target_link_libraries_ifdef feature target)
  if(${feature})
    target_link_libraries(${target} ${ARGN})
  endif()
endfunction()

macro(add_subdirectory_ifdef feature dir)
  if(${feature})
    add_subdirectory(${dir} ${ARGN})
  endif()
endmacro()
