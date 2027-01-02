cmake_minimum_required(VERSION 3.10)

# Select the same host target and artifact path even when Cargo has a default target.
execute_process(
	COMMAND rustc --print host-tuple
	WORKING_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}"
	OUTPUT_VARIABLE host
	OUTPUT_STRIP_TRAILING_WHITESPACE
	RESULT_VARIABLE status)
if(NOT status STREQUAL "0" OR NOT host)
	message(FATAL_ERROR "Could not determine the Rust host target")
endif()

set(target_dir "${CMAKE_CURRENT_BINARY_DIR}/cargo-target")
set(release_dir "${target_dir}/${host}/release")

if(WIN32)
	set(shared_lib "${release_dir}/wasmtools.dll")
	set(link_lib "${release_dir}/wasmtools.dll.lib")
	set(build_byproducts "${shared_lib}" "${link_lib}")
elseif(APPLE)
	set(shared_lib "${release_dir}/libwasmtools.dylib")
	set(link_lib "${shared_lib}")
	set(build_byproducts "${shared_lib}")
else()
	set(shared_lib "${release_dir}/libwasmtools.so")
	set(link_lib "${shared_lib}")
	set(build_byproducts "${shared_lib}")
endif()

include(ExternalProject)
ExternalProject_Add(
	wasm-tools-crate
	DOWNLOAD_COMMAND ""
	CONFIGURE_COMMAND ""
	INSTALL_COMMAND ""
	BUILD_COMMAND ${CMAKE_COMMAND} -E env
		"CARGO_TARGET_DIR=${target_dir}"
		cargo build --release --target "${host}"
	COMMAND ${CMAKE_COMMAND} -E copy_if_different "${shared_lib}" "${CMAKE_BINARY_DIR}"
	BUILD_BYPRODUCTS ${build_byproducts}
	BINARY_DIR "${CMAKE_CURRENT_SOURCE_DIR}"
	BUILD_ALWAYS ON)
add_library(wasm-tools INTERFACE)
add_dependencies(wasm-tools wasm-tools-crate)

target_link_libraries(wasm-tools INTERFACE "${link_lib}")
if(NOT WIN32)
	set(CMAKE_EXE_LINKER_FLAGS "${CMAKE_EXE_LINKER_FLAGS} -Wl,-rpath='$ORIGIN'")
endif()

target_include_directories(wasm-tools INTERFACE "${CMAKE_CURRENT_SOURCE_DIR}/include")
