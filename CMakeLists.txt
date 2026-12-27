cmake_minimum_required(VERSION 3.10)
project(swipl-xpce)

include("../cmake/PrologPackage.cmake")
include(XPCEConfig)

# cmake/PackageSelection.cmake already checked this is a 64 bit
# target and SDL3 is around.
set(HAVE_GUI ON)

if(HAVE_GUI)

if(APPLE)
  # Cocoa headers use blocks, nullability and instancetype, which only
  # Clang understands, so the Objective-C part must be built by Clang
  # even when the rest of the system is built by, say, MacPorts GCC.
  # CMake would otherwise default CMAKE_OBJC_COMPILER to CMAKE_C_COMPILER.
  # The C/Objective-C boundary in src/sdl/sdlnsmenu.h is plain C, so
  # mixing the two compilers is safe.
  if(NOT CMAKE_OBJC_COMPILER)
    execute_process(COMMAND xcrun --find clang
		    OUTPUT_VARIABLE XCRUN_CLANG
		    OUTPUT_STRIP_TRAILING_WHITESPACE
		    ERROR_QUIET)
    if(XCRUN_CLANG)
      set(CMAKE_OBJC_COMPILER ${XCRUN_CLANG})
    endif()
  endif()
  enable_language(OBJC)
endif()

find_package(SDL3 REQUIRED CONFIG REQUIRED COMPONENTS SDL3-shared)
find_package(SDL3_image REQUIRED CONFIG)
find_package(PkgConfig REQUIRED)
pkg_check_modules(CAIRO REQUIRED IMPORTED_TARGET cairo)
pkg_check_modules(PANGO REQUIRED IMPORTED_TARGET pango)
pkg_check_modules(PANGOCAIRO REQUIRED IMPORTED_TARGET pangocairo)
set(GUI_LIBRARIES
    SDL3::SDL3
    SDL3_image::SDL3_image
    PkgConfig::CAIRO
    PkgConfig::PANGO
    PkgConfig::PANGOCAIRO)
# SDL3_sound decodes MP3, Ogg Vorbis, FLAC, etc. for class sound.
# Without it, class sound only loads WAV files.
find_package(SDL3_sound CONFIG QUIET)
if(SDL3_sound_FOUND)
  set(HAVE_SDL3_SOUND 1)
  list(APPEND GUI_LIBRARIES SDL3_sound::SDL3_sound)
endif()
if(APPLE)
  list(APPEND GUI_LIBRARIES "-framework Cocoa")
elseif(NOT WIN32)
  # GIO is used to read the GNOME appearance settings (accent colour,
  # dark/light) from the XDG Desktop Portal.  See sdlgnomecolour.c.
  pkg_check_modules(GIO IMPORTED_TARGET gio-2.0)
  if(GIO_FOUND)
    set(HAVE_GIO 1)
    list(APPEND GUI_LIBRARIES PkgConfig::GIO)
  endif()
endif()

# Video: XPCE_VIDEO is auto, native, ffmpeg or off.  auto uses Media
# Foundation on Windows, AVFoundation on macOS and ffmpeg elsewhere, if
# it is found.
set(XPCE_VIDEO auto CACHE STRING "Video backend: auto, native, ffmpeg or off")
if(WIN32 AND (XPCE_VIDEO STREQUAL "auto" OR XPCE_VIDEO STREQUAL "native"))
  set(HAVE_VIDEO_MF 1)
  list(APPEND GUI_LIBRARIES mfplat mfreadwrite mfuuid ole32)
elseif(APPLE AND (XPCE_VIDEO STREQUAL "auto" OR XPCE_VIDEO STREQUAL "native"))
  set(HAVE_VIDEO_AVF 1)
  list(APPEND GUI_LIBRARIES "-framework AVFoundation" "-framework CoreMedia"
			    "-framework CoreVideo" "-framework VideoToolbox")
elseif(XPCE_VIDEO STREQUAL "auto" OR XPCE_VIDEO STREQUAL "ffmpeg")
  pkg_check_modules(FFMPEG IMPORTED_TARGET libavformat libavcodec libavutil)
  if(FFMPEG_FOUND)
    set(HAVE_VIDEO_FFMPEG 1)
    list(APPEND GUI_LIBRARIES PkgConfig::FFMPEG)
  elseif(XPCE_VIDEO STREQUAL "ffmpeg")
    message(FATAL_ERROR "XPCE_VIDEO=ffmpeg, but ffmpeg was not found")
  endif()
endif()

if(WIN32)
  set(O_XOS 1)
  set(O_DOSFILENAMES 1)
  set(O_HASSHARES 1)
  set(HAVE_WINSOCK 1)
  list(APPEND GUI_LIBRARIES ws2_32.lib)
endif()

include(QLF)
include(XPCESources)

set(PCE_MACHINE ${SWIPL_ARCH})
set(PCE_OS ${CMAKE_HOST_SYSTEM_NAME})
file(READ ${CMAKE_CURRENT_SOURCE_DIR}/VERSION PCE_VERSION)
string(STRIP "${PCE_VERSION}" PCE_VERSION)
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS
	     ${CMAKE_CURRENT_SOURCE_DIR}/VERSION)

configure_file(config.h.cmake config.h)

################
# Build pl2xpce shared object

# -DSWI is required for the interface only
add_compile_options(-DHAVE_CONFIG_H)
if(UNIX)
  add_compile_options(-DSWI)
endif()

set(cdirs adt ari box evt fmt gnu gra img itf ker men msg msw
    prg rel rgx txt unx win x11 sdl)
file(GLOB files RELATIVE "${CMAKE_CURRENT_SOURCE_DIR}/src"
     "${CMAKE_CURRENT_SOURCE_DIR}/src/h/*.h")
foreach(d ${cdirs})
  file(GLOB tmp RELATIVE "${CMAKE_CURRENT_SOURCE_DIR}/src"
       "${CMAKE_CURRENT_SOURCE_DIR}/src/${d}/*.c"
       "${CMAKE_CURRENT_SOURCE_DIR}/src/${d}/*.m")
  list(APPEND files ${tmp})
endforeach()

add_custom_command(
    OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/h/names.ih
	   ${CMAKE_CURRENT_BINARY_DIR}/h/names.ic
    COMMAND ${CMAKE_COMMAND} -E make_directory ${CMAKE_CURRENT_BINARY_DIR}/h
    COMMAND find_names ${CMAKE_CURRENT_BINARY_DIR}/h/names.ic
                       ${CMAKE_CURRENT_BINARY_DIR}/h/names.ih
                       -- ${files}
    WORKING_DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR}/src
    DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/src/namedb.txt
    COMMENT "Collecting NAME_ declarations")

add_custom_target(
    xpce_names
    DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/h/names.ih)

add_executable(find_names src/find_names.c)

swipl_plugin(
    pl2xpce
    C_SOURCES ${XPCE_SOURCES} ${HOST_INTERFACE_SOURCES}
    C_LIBS ${GUI_LIBRARIES} ${JPEG_LIBRARIES}
    PL_LIBS)
add_dependencies(plugin_pl2xpce xpce_names)
set_property(TARGET plugin_pl2xpce PROPERTY
	     C_VISIBILITY_PRESET hidden)

target_include_directories(
    plugin_pl2xpce BEFORE PRIVATE
    ${CMAKE_CURRENT_BINARY_DIR}
    ${CMAKE_CURRENT_SOURCE_DIR}/src
    ${GUI_INCLUDE_DIRS})

if(MINGW_ROOT)
get_target_mingw_dlls(DirectDLLS plugin_pl2xpce)
add_mingw_indirect_deps(DLLS ${DirectDLLS})
install_dll(${DLLS})
endif()

################
# Tests

# XPCE needs a display.  SDL's dummy driver provides a headless one, so the
# test sets that require a display (bom, selection, image) run everywhere
# rather than being skipped, and the result does not depend on whether the
# build host happens to have a window server.
set(XPCE_TEST_ENV "SDL_VIDEODRIVER=dummy")

# On little-endian POWER, SDL3's AltiVec code scrambles the bytes when
# SDL_ConvertSurface() converts XRGB8888, BGRA8888 or XBGR8888 to
# ARGB8888 (seen with SDL 3.4.20 and upstream main).  That fails the
# pixel tests (camera, sdl_texture, ...).  Drop this once SDL is fixed.
if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(ppc64le|powerpc64le)$")
  list(APPEND XPCE_TEST_ENV "SDL_CPU_FEATURE_MASK=-altivec")
endif()

# And it must not read the Defaults file of whoever is running the tests:
# a preference of theirs is not a reason for the suite to fail.  See the
# `xpce_defaults' flag.
set(XPCE_TEST_OPTIONS -Dxpce_defaults=none)

test_libs(xpce OPTIONS ${XPCE_TEST_OPTIONS})
set_tests_properties(xpce:xpce PROPERTIES ENVIRONMENT "${XPCE_TEST_ENV}")
add_subdirectory(tests)

################
# Create indexes

set(XPCE_BUILD_HOME      ${SWIPL_BUILD_HOME}/xpce)
set(XPCE_BUILD_LIBRARY   ${XPCE_BUILD_HOME}/prolog/lib)
set(XPCE_PREDICATE_INDEX ${XPCE_BUILD_LIBRARY}/INDEX.pl)
set(XPCE_CLASS_INDEX     ${XPCE_BUILD_LIBRARY}/CLASSINDEX.pl)

set(SWIPL_COMMAND_DEPENDS plugin_pl2xpce)
set(SWIPL_QLF_BASE        ${XPCE_BUILD_LIBRARY})

# The indexes must be rebuilt when a source changes.  These are the
# files prolog/lib/MKINDEX.pl scans.  A target in DEPENDS only orders
# the build, so list the files themselves.
set(XPCE_INDEX_SOURCES)
foreach(d prolog/lib prolog/lib/swi)
  string(REGEX REPLACE "/" "_" filevar ${d})
  foreach(f ${XPCE_DATA_${filevar}})
    if(f MATCHES "[.]pl$")
      list(APPEND XPCE_INDEX_SOURCES ${CMAKE_CURRENT_SOURCE_DIR}/${d}/${f})
    endif()
  endforeach()
endforeach()
list(APPEND XPCE_INDEX_SOURCES
     ${CMAKE_CURRENT_SOURCE_DIR}/prolog/lib/trace/browse.pl)

add_swipl_target(
    xpce-predicate-index
    OUTPUT  ${XPCE_PREDICATE_INDEX}
    COMMAND "make_library_index('${XPCE_BUILD_LIBRARY}')"
    DEPENDS library_index ${XPCE_INDEX_SOURCES}
    QUIET
    COMMENT "-- Building xpce predicate index")
add_swipl_target(
    xpce-class-index
    OUTPUT  ${XPCE_CLASS_INDEX}
    COMMAND "pce_make_library_index('${XPCE_BUILD_LIBRARY}')"
    DEPENDS xpce-predicate-index ${XPCE_INDEX_SOURCES}
    COMMENT "-- Building xpce class index")

set(SWIPL_COMMAND_DEPENDS ${SWIPL_COMMAND_DEPENDS}
    xpce-predicate-index xpce-class-index)

if(INSTALL_QLF)
  add_dependencies(library_qlf xpce-predicate-index xpce-class-index)
endif()

add_subdirectory(man/refmanual)

add_qcompile_target(pce               SOURCES ${XPCE_QLF_pce})
add_qcompile_target(emacs/emacs	      SOURCES ${XPCE_QLF_emacs}
				      DEPENDS qlf-pce)
add_qcompile_target(trace/trace       SOURCES ${XPCE_QLF_trace}
				      EXPECTDEPS "library(debug)"
				      DEPENDS qlf-emacs-emacs)
add_qcompile_target(emacs/prolog_mode DEPENDS qlf-emacs-emacs
				      EXPECTDEPS "library(debug)")

################
# Install

# Install the data files
foreach(d ${XPCE_DATA_DIRS})
    string(REGEX REPLACE "/" "_" filevar ${d})
    prepend(files ${d} ${XPCE_DATA_${filevar}})
    install_src(pkg_xpce_${filevar}
		FILES ${files}
		DESTINATION ${SWIPL_INSTALL_PREFIX}/xpce/${d})
endforeach()

install_src(pkg_xpce_defaults
	    FILES Defaults.user
	    DESTINATION ${SWIPL_INSTALL_PREFIX}/xpce)
install_src(pkg_xpce_rc
	    FILES swipl/swipl-rc
	    DESTINATION ${SWIPL_INSTALL_PREFIX}/xpce/prolog)
# Add to the demo programs of the core system
install_src(pkg_xpce_core_demo
	    FILES demo/hello_gui.pl
	    DESTINATION ${SWIPL_INSTALL_PREFIX}/demo)

set(XPCE_LINK_RC swipl swipl-win ${EPILOG_APP})
list(REMOVE_DUPLICATES XPCE_LINK_RC)

# Install the link file
foreach(rc ${XPCE_LINK_RC})
  install(FILES swipl/swipl-rc
	  DESTINATION ${SWIPL_INSTALL_PREFIX}
	  RENAME ${rc}.rc)
endforeach()

else(HAVE_GUI)
add_custom_target(pl2xpce COMMENT "dummy target to avoid breaking build without GUI")
endif(HAVE_GUI)
