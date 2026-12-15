# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

macro(import_kconfig kconfig_file)
  if(NOT EXISTS "${kconfig_file}")
    message(FATAL_ERROR "Missing ${kconfig_file}; run `just menuconfig` first")
  endif()
  set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "${kconfig_file}")

  # Read Kconfig assignments as data, never as CMake commands.
  file(STRINGS "${kconfig_file}" _kconfig_lines REGEX "^(CONFIG_|# CONFIG_)")
  foreach(_line IN LISTS _kconfig_lines)
    if(_line MATCHES "^# (CONFIG_[A-Za-z0-9_]+) is not set$")
      set(${CMAKE_MATCH_1} OFF)
    elseif(_line MATCHES "^(CONFIG_[A-Za-z0-9_]+)=\"(.*)\"$")
      set(${CMAKE_MATCH_1} "${CMAKE_MATCH_2}")
    elseif(_line MATCHES "^(CONFIG_[A-Za-z0-9_]+)=(.*)$")
      set(${CMAKE_MATCH_1} "${CMAKE_MATCH_2}")
    endif()
  endforeach()
  unset(_kconfig_lines)
  unset(_line)
endmacro()
