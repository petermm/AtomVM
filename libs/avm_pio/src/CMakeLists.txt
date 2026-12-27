# This file is part of AtomVM.
# Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

project(avm_pio)

include(BuildErlang)
include(../../../version.cmake)

pack_archive(avm_pio ERLC_FLAGS +warnings_as_errors MODULES pio pio_asm pio_program ws2812 onewire)

set(AVM_PIO_DEST lib/atomvm/lib/avm_pio-${ATOMVM_BASE_VERSION})
install(DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/beams/
    DESTINATION ${AVM_PIO_DEST}/ebin FILES_MATCHING PATTERN "*.beam")
install(FILES ${CMAKE_CURRENT_BINARY_DIR}/avm_pio.avm DESTINATION ${AVM_PIO_DEST}/ebin)
install(DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR}/
    DESTINATION ${AVM_PIO_DEST}/src FILES_MATCHING PATTERN "*.erl")
