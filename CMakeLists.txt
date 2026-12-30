cmake_minimum_required(VERSION 3.20)
project(fortweb VERSION 0.1.0 LANGUAGES C Fortran)

option(FORTWEB_BUILD_TESTS "Build fortweb tests" ${PROJECT_IS_TOP_LEVEL})

if(NOT TARGET fortstd::fortstd)
    include(FetchContent)
    FetchContent_Declare(fortstd
        GIT_REPOSITORY https://github.com/lazy-fortran/fortstd.git
        GIT_TAG fc88cbc5a3b66dc4f01b0e8830505efe02612afb
    )
    FetchContent_MakeAvailable(fortstd)
endif()

if(NOT TARGET fortcrypt::fortcrypt)
    include(FetchContent)
    FetchContent_Declare(fortcrypt
        GIT_REPOSITORY https://github.com/lazy-fortran/fortcrypt.git
        GIT_TAG 77084e69022e74524f13c35d0fadf21372898647
    )
    FetchContent_MakeAvailable(fortcrypt)
endif()

if(NOT TARGET fortzip::fortzip)
    include(FetchContent)
    FetchContent_Declare(fortzip
        GIT_REPOSITORY https://github.com/lazy-fortran/fortzip.git
        GIT_TAG 594f94881c50ec40ad56361951911e97b304f6cc
    )
    FetchContent_MakeAvailable(fortzip)     # it has no CMake build of its own
    file(GLOB FORTZIP_SOURCES CONFIGURE_DEPENDS "${fortzip_SOURCE_DIR}/src/*.f90")
    add_library(fortzip ${FORTZIP_SOURCES})
    add_library(fortzip::fortzip ALIAS fortzip)
    set_target_properties(fortzip PROPERTIES
        Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules"
        POSITION_INDEPENDENT_CODE ON
    )
    target_include_directories(fortzip PUBLIC "${CMAKE_CURRENT_BINARY_DIR}/modules" "${fortzip_SOURCE_DIR}/src")
endif()

file(GLOB FORTWEB_SOURCES CONFIGURE_DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/src/*.f90")
add_library(fortweb ${FORTWEB_SOURCES})
add_library(fortweb::fortweb ALIAS fortweb)
set_target_properties(fortweb PROPERTIES
    Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules"
    POSITION_INDEPENDENT_CODE ON
)
target_link_libraries(fortweb PUBLIC fortstd::fortstd fortcrypt::fortcrypt PRIVATE fortzip::fortzip)
target_include_directories(fortweb PUBLIC "${CMAKE_CURRENT_BINARY_DIR}/modules")
# The parsers read bytes of strangers, so they keep their bounds checks.
if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
    target_compile_options(fortweb PRIVATE $<$<COMPILE_LANGUAGE:Fortran>:-fcheck=bounds>)
endif()

if(FORTWEB_BUILD_TESTS)
    enable_testing()
    add_library(fortweb_test_site STATIC test/hub_site.f90)
    set_target_properties(fortweb_test_site PROPERTIES Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/test_modules")
    target_link_libraries(fortweb_test_site PUBLIC fortweb fortzip::fortzip)
    target_include_directories(fortweb_test_site PUBLIC "${CMAKE_CURRENT_BINARY_DIR}/test_modules")
    foreach(name IN ITEMS events fetch hub hub_random message server services static tls url)
        add_executable(fortweb_test_${name} test/test_${name}.f90)
        target_link_libraries(fortweb_test_${name} PRIVATE fortweb_test_site)
        add_test(NAME fortweb_${name} COMMAND fortweb_test_${name} WORKING_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}")
    endforeach()
endif()
