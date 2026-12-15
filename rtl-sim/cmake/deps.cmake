# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

if(CONFIG_DRAM_BACKEND_DRAMSIM3)
  set(_dramsim3_lib "${ANSERCORE_INSTALL_DIR}/lib/libdramsim3.a")
  if(NOT EXISTS "${_dramsim3_lib}")
    message(FATAL_ERROR "Missing ${_dramsim3_lib}; run `just setup` first")
  endif()

  add_library(dramsim3::dramsim3 STATIC IMPORTED)
  set_target_properties(dramsim3::dramsim3 PROPERTIES
    IMPORTED_LOCATION "${_dramsim3_lib}"
    INTERFACE_INCLUDE_DIRECTORIES "${ANSERCORE_INSTALL_DIR}/include"
  )
  unset(_dramsim3_lib)
endif()
