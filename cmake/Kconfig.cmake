# SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
# SPDX-License-Identifier: MulanPSL-2.0

set(kconfig_file "${root}/.config")
if(NOT EXISTS "${kconfig_file}")
    message(FATAL_ERROR "Missing .config; run just menuconfig first")
endif()

# Use the same resolved Kconfig values for CMake and C++.
find_program(GENCONFIG genconfig REQUIRED)
set(kconfig_dir "${CMAKE_CURRENT_BINARY_DIR}/generated")
file(MAKE_DIRECTORY "${kconfig_dir}")
set(kconfig_header "${kconfig_dir}/autoconf.h")
set(genconfig_command "${CMAKE_COMMAND}" -E env "KCONFIG_CONFIG=${kconfig_file}"
    "${GENCONFIG}" --header-path "${kconfig_header}")
execute_process(
    COMMAND ${genconfig_command}
        --config-out "${kconfig_dir}/.config" --file-list "${kconfig_dir}/inputs"
    WORKING_DIRECTORY "${root}"
    COMMAND_ERROR_IS_FATAL ANY)

file(STRINGS "${kconfig_dir}/inputs" kconfig_inputs)
list(TRANSFORM kconfig_inputs PREPEND "${root}/")
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS
    "${kconfig_file}" ${kconfig_inputs})

# Allow Ninja to restore the header after a clean without reconfiguring.
add_custom_command(OUTPUT "${kconfig_header}"
    COMMAND ${genconfig_command} WORKING_DIRECTORY "${root}" VERBATIM)

# Read Kconfig assignments as data, never as CMake commands.
file(STRINGS "${kconfig_dir}/.config" kconfig_lines REGEX "^(CONFIG_|# CONFIG_)")
foreach(line IN LISTS kconfig_lines)
    if(line MATCHES "^# (CONFIG_[A-Za-z0-9_]+) is not set$")
        set(${CMAKE_MATCH_1} OFF)
    elseif(line MATCHES "^(CONFIG_[A-Za-z0-9_]+)=\"(.*)\"$")
        set(${CMAKE_MATCH_1} "${CMAKE_MATCH_2}")
    elseif(line MATCHES "^(CONFIG_[A-Za-z0-9_]+)=(.*)$")
        set(${CMAKE_MATCH_1} "${CMAKE_MATCH_2}")
    endif()
endforeach()
