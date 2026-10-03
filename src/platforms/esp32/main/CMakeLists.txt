#
# This file is part of AtomVM.
#
# Copyright 2022 Davide Bettio <davide@uninstall.it>
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#    http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
#

set(MAIN_COMPONENT_SRCS
    "main.c"
)

# Matter controller BSS is large; move CHIP/esp_matter/OpenThread BSS to PSRAM
# when SPIRAM_ALLOW_BSS_SEG_EXTERNAL_MEMORY is enabled (see linker.lf).
set(MAIN_LDFRAGMENTS "")
if(EXISTS "${CMAKE_CURRENT_LIST_DIR}/linker.lf" AND DEFINED ENV{ESP_MATTER_PATH})
    set(MAIN_LDFRAGMENTS "linker.lf")
endif()

idf_component_register(SRCS ${MAIN_COMPONENT_SRCS}
                       REQUIRES "spi_flash"
                       PRIV_REQUIRES "libatomvm" "avm_sys"
                       LDFRAGMENTS ${MAIN_LDFRAGMENTS})

# IDF's prebuilt libopenthread_br.a calls mdns_* APIs, but components/openthread
# only declares the mdns dependency for OPENTHREAD_RADIO_TREL. Without this the
# link fails with undefined references to mdns_delegate_hostname_*/
# mdns_service_*_for_host, because mdns ends up before libopenthread_br.a.
if(CONFIG_OPENTHREAD_BORDER_ROUTER)
    idf_component_get_property(_ot_lib openthread COMPONENT_LIB)
    idf_component_get_property(_mdns_lib espressif__mdns COMPONENT_LIB)
    if(_ot_lib AND _mdns_lib)
        target_link_libraries(${_ot_lib} INTERFACE ${_mdns_lib})
    endif()
endif()

target_compile_features(${COMPONENT_LIB} INTERFACE c_std_11)
