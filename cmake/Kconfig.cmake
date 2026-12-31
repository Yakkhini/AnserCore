# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

set(kconfig_file "${out}/config")
if(NOT EXISTS "${kconfig_file}")
    message(FATAL_ERROR "Missing resolved configuration; run just sim-build")
endif()
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "${kconfig_file}")

# Read Kconfig assignments as data, never as CMake commands.
file(STRINGS "${kconfig_file}" kconfig_lines REGEX "^(CONFIG_|# CONFIG_)")
foreach(line IN LISTS kconfig_lines)
    if(line MATCHES "^# (CONFIG_[A-Za-z0-9_]+) is not set$")
        set(${CMAKE_MATCH_1} OFF)
    elseif(line MATCHES "^(CONFIG_[A-Za-z0-9_]+)=\"(.*)\"$")
        set(${CMAKE_MATCH_1} "${CMAKE_MATCH_2}")
    elseif(line MATCHES "^(CONFIG_[A-Za-z0-9_]+)=(.*)$")
        set(${CMAKE_MATCH_1} "${CMAKE_MATCH_2}")
    endif()
endforeach()
