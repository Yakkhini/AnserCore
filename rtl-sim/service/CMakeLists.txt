# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

target_sources(rtlsim PRIVATE
  service.cpp
  lightsss/lightsss.cpp
  memory/memory.cpp
)

if(NOT CONFIG_DRAM_BACKEND_SIMPLE AND NOT CONFIG_DRAM_BACKEND_DRAMSIM3)
  message(FATAL_ERROR "No DRAM backend selected; run `just menuconfig`")
endif()

target_sources_ifdef(CONFIG_DRAM_BACKEND_SIMPLE rtlsim PRIVATE
  memory/dram/simple/simple.cpp
)
target_sources_ifdef(CONFIG_DRAM_BACKEND_DRAMSIM3 rtlsim PRIVATE
  memory/dram/dramsim3/dramsim3.cpp
)
target_compile_definitions_ifdef(CONFIG_DRAM_BACKEND_DRAMSIM3 rtlsim PUBLIC
  EMU_DRAMSIM3
)
target_link_libraries_ifdef(CONFIG_DRAM_BACKEND_DRAMSIM3 rtlsim PRIVATE
  dramsim3::dramsim3
)
