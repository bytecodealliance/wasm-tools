cmake_minimum_required(VERSION 3.10)

set(_WASM_TOOLS_CARGO_BIN "cargo")
if(DEFINED ENV{CARGO} AND NOT "$ENV{CARGO}" STREQUAL "")
	file(TO_CMAKE_PATH "$ENV{CARGO}" _WASM_TOOLS_CARGO_BIN)
endif()

execute_process(
	COMMAND "${_WASM_TOOLS_CARGO_BIN}" metadata --format-version 1 --no-deps
	WORKING_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}"
	RESULT_VARIABLE _WASM_TOOLS_META_RC
	OUTPUT_VARIABLE _WASM_TOOLS_META_JSON
	ERROR_QUIET
)

if(_WASM_TOOLS_META_RC EQUAL 0 AND NOT "${_WASM_TOOLS_META_JSON}" STREQUAL "")
	if(CMAKE_VERSION VERSION_GREATER_EQUAL "3.19")
		string(JSON _WASM_TOOLS_RAW_TARGET_DIR ERROR_VARIABLE _WASM_TOOLS_JSON_ERR GET "${_WASM_TOOLS_META_JSON}" "target_directory")
		if(_WASM_TOOLS_JSON_ERR)
			set(_WASM_TOOLS_RAW_TARGET_DIR "")
		endif()
	elseif("${_WASM_TOOLS_META_JSON}" MATCHES "\"target_directory\":\"(([^\"\\\\]|\\\\.)*)\"")
		string(REPLACE "\\\\" "/" _WASM_TOOLS_RAW_TARGET_DIR "${CMAKE_MATCH_1}")
	else()
		set(_WASM_TOOLS_RAW_TARGET_DIR "")
	endif()
endif()

if(NOT "${_WASM_TOOLS_RAW_TARGET_DIR}" STREQUAL "")
	file(TO_CMAKE_PATH "${_WASM_TOOLS_RAW_TARGET_DIR}" WASM_TOOLS_TARGET_DIR)
elseif(DEFINED ENV{CARGO_TARGET_DIR} AND NOT "$ENV{CARGO_TARGET_DIR}" STREQUAL "")
	file(TO_CMAKE_PATH "$ENV{CARGO_TARGET_DIR}" _WASM_TOOLS_ENV_TARGET_DIR)
	if(IS_ABSOLUTE "${_WASM_TOOLS_ENV_TARGET_DIR}")
		set(WASM_TOOLS_TARGET_DIR "${_WASM_TOOLS_ENV_TARGET_DIR}")
	else()
		get_filename_component(WASM_TOOLS_TARGET_DIR "${_WASM_TOOLS_ENV_TARGET_DIR}" ABSOLUTE BASE_DIR "${CMAKE_CURRENT_SOURCE_DIR}")
	endif()
else()
	set(WASM_TOOLS_TARGET_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../../target")
endif()

if(DEFINED ENV{CARGO_BUILD_TARGET} AND NOT "$ENV{CARGO_BUILD_TARGET}" STREQUAL "")
	set(_WASM_TOOLS_PROFILE_DIR "${WASM_TOOLS_TARGET_DIR}/$ENV{CARGO_BUILD_TARGET}/release")
else()
	set(_WASM_TOOLS_PROFILE_DIR "${WASM_TOOLS_TARGET_DIR}/release")
endif()

# Copy shared library into build directory
if(WIN32)
	set(WASM_TOOLS_INSTALL_COMMAND ${CMAKE_COMMAND} -E copy_if_different
		"${_WASM_TOOLS_PROFILE_DIR}/wasmtools.dll"
		"${CMAKE_BINARY_DIR}")
elseif(APPLE)
	set(WASM_TOOLS_INSTALL_COMMAND ${CMAKE_COMMAND} -E copy_if_different
		"${_WASM_TOOLS_PROFILE_DIR}/libwasmtools.dylib"
		"${CMAKE_BINARY_DIR}")
else()
	set(WASM_TOOLS_INSTALL_COMMAND ${CMAKE_COMMAND} -E copy_if_different
		"${_WASM_TOOLS_PROFILE_DIR}/libwasmtools.so"
		"${CMAKE_BINARY_DIR}")
endif()

include(ExternalProject)
ExternalProject_Add(
	wasm-tools-crate
	DOWNLOAD_COMMAND ""
	CONFIGURE_COMMAND ""
	INSTALL_COMMAND "${WASM_TOOLS_INSTALL_COMMAND}"
	BUILD_COMMAND "${_WASM_TOOLS_CARGO_BIN}" build --release
	BINARY_DIR ${CMAKE_CURRENT_SOURCE_DIR}
	BUILD_ALWAYS ON)
add_library(wasm-tools INTERFACE)
add_dependencies(wasm-tools wasm-tools-crate)

if(WIN32)
	target_link_libraries(wasm-tools INTERFACE "${_WASM_TOOLS_PROFILE_DIR}/wasmtools.dll.lib")
elseif(APPLE)
	target_link_libraries(wasm-tools INTERFACE "${_WASM_TOOLS_PROFILE_DIR}/libwasmtools.dylib")
	set(CMAKE_EXE_LINKER_FLAGS "${CMAKE_EXE_LINKER_FLAGS} -Wl,-rpath='$ORIGIN'")
else()
	target_link_libraries(wasm-tools INTERFACE "${_WASM_TOOLS_PROFILE_DIR}/libwasmtools.so")
	set(CMAKE_EXE_LINKER_FLAGS "${CMAKE_EXE_LINKER_FLAGS} -Wl,-rpath='$ORIGIN'")
endif()

target_include_directories(wasm-tools INTERFACE ${CMAKE_CURRENT_SOURCE_DIR}/include)
