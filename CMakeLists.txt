cmake_minimum_required(VERSION 3.20)
project(fortweb VERSION 0.1.0 LANGUAGES C Fortran)

option(FORTWEB_BUILD_TESTS "Build fortweb tests" ${PROJECT_IS_TOP_LEVEL})

if(NOT TARGET fortstd::fortstd)
    include(FetchContent)
    FetchContent_Declare(fortstd
        GIT_REPOSITORY https://github.com/lazy-fortran/fortstd.git
        GIT_TAG 1483154066a4277e37ff7adb860be2e7f756b932
    )
    FetchContent_MakeAvailable(fortstd)
endif()

file(GLOB FORTWEB_SOURCES CONFIGURE_DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/src/*.f90")
add_library(fortweb ${FORTWEB_SOURCES})
add_library(fortweb::fortweb ALIAS fortweb)
set_target_properties(fortweb PROPERTIES
    Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules"
    POSITION_INDEPENDENT_CODE ON
)
target_link_libraries(fortweb PUBLIC fortstd::fortstd)
target_include_directories(fortweb PUBLIC "${CMAKE_CURRENT_BINARY_DIR}/modules")
# The parsers read bytes of strangers, so they keep their bounds checks.
if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
    target_compile_options(fortweb PRIVATE $<$<COMPILE_LANGUAGE:Fortran>:-fcheck=bounds>)
endif()

if(FORTWEB_BUILD_TESTS)
    enable_testing()
    foreach(name IN ITEMS events message server services url)
        add_executable(fortweb_test_${name} test/test_${name}.f90)
        target_link_libraries(fortweb_test_${name} PRIVATE fortweb)
        add_test(NAME fortweb_${name} COMMAND fortweb_test_${name})
    endforeach()
endif()
