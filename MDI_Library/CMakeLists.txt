# Macro to convert strings to lists
macro(string_to_list _VAR _STR)
    STRING(REPLACE "  " " " ${_VAR} "${_STR}")
    STRING(REPLACE " " ";" ${_VAR} "${_STR}")
endmacro(string_to_list _VAR _STR)

include(GNUInstallDirs)
include(CMakePackageConfigHelpers)

# Confirm that "language" is a valid value
if( language AND (NOT language STREQUAL "C") AND (NOT language STREQUAL "CXX") AND (NOT language STREQUAL "Fortran") AND (NOT language STREQUAL "Python") )
   message( FATAL_ERROR "Value of language not recognized. Accepted values are: C; CXX; Fortran; Python." )
endif()

# Set flag for whether to build plugins
if( ${plugins} )
  add_definitions(-D_MDI_PLUGIN_SUPPORT=1)
else()
  add_definitions(-D_MDI_PLUGIN_SUPPORT=0)
endif()

# Construct the list of source files
list(APPEND sources "mdi.c")
list(APPEND sources "mdi_global.h")
list(APPEND sources "mdi_global.c")
list(APPEND sources "mdi_general.h")
list(APPEND sources "mdi_general.c")
list(APPEND sources "mdi_mpi.h")
list(APPEND sources "mdi_mpi.c")
list(APPEND sources "mdi_tcp.h")
list(APPEND sources "mdi_tcp.c")
list(APPEND sources "mdi_test.h")
list(APPEND sources "mdi_test.c")
if( ${plugins} )
  list(APPEND sources "mdi_lib.h")
  list(APPEND sources "mdi_lib.c")

  # Either add Python Plugin support, or Python Plugin stubs
  if ( Python_Development_FOUND )
    list(APPEND sources "mdi_plug_py.h")
    list(APPEND sources "mdi_plug_py.c")
  else()
    message( WARNING "Could not find Python development libraries.  Compiling without Python plugin support." )
    list(APPEND sources "${CMAKE_CURRENT_SOURCE_DIR}/STUBS_Python/mdi_plug_py.h")
    list(APPEND sources "${CMAKE_CURRENT_SOURCE_DIR}/STUBS_Python/mdi_plug_py.c")
  endif()
endif()

# Add MPI stubs, if needed
if( mpi STREQUAL "OFF" )
   list(APPEND sources "${CMAKE_CURRENT_SOURCE_DIR}/STUBS_MPI/mpi.h")
endif()

# Add Fortran support, if requested
if( use_Fortran )
   list(APPEND sources "mdi_f90.F90")
endif()

# Set whether MDI should be built as a shared or static library
if ( libtype STREQUAL "SHARED" )
   set(BUILD_SHARED_LIBS ON)
endif()
if ( (NOT BUILD_SHARED_LIBS) AND MDI_Python )
   message( WARNING "Python support requires that the MDI Library be compiled as a shared library.  Turning on shared library build.  To disable this warning, set -DBUILD_SHARED_LIBS=ON or -DMDI_Python=OFF." )
   set(BUILD_SHARED_LIBS ON)
endif()
if (BUILD_SHARED_LIBS)
   set(mdi_STATIC_BUILD OFF)
else()
   set(mdi_STATIC_BUILD ON)
endif()

# Add the MDI target
add_library(mdi)

# Add the source files
target_sources(mdi
        PRIVATE ${sources})

# If this is a static library, should compile with position independent code
if ( mdi_STATIC_BUILD )
  set_target_properties(mdi PROPERTIES POSITION_INDEPENDENT_CODE ON)
endif()

# Set API version of MDI Library
set_target_properties(mdi PROPERTIES SOVERSION 1)  # bump whenever interface has changes or removals

# If this is a Windows build, link to ws2_32
if(WIN32)
  target_link_libraries(mdi PRIVATE wsock32 ws2_32)
endif()

# Link to libdl, which is used for the plugin system
if(NOT WIN32)
  target_link_libraries(mdi PRIVATE dl)
endif()

# gfortran has trouble identifying windows, so use CMake to set the appropriate defines
if(WIN32)
  add_definitions(-DMDI_WINDOWS=1)
else()
  add_definitions(-DMDI_WINDOWS=0)
endif()

# Include and link to MPI
if( mpi STREQUAL "ON" )

   # Include MPI
   string_to_list(MPI_C_COMPILE_OPTIONS   "${MPI_C_COMPILE_FLAGS}")
   string_to_list(MPI_C_LINK_OPTIONS      "${MPI_C_LINK_FLAGS}")

   target_include_directories(mdi PRIVATE ${MPI_C_INCLUDE_PATH})
   target_compile_options(mdi PRIVATE ${MPI_C_COMPILE_OPTIONS})
   target_link_libraries(mdi PRIVATE ${MPI_C_LIBRARIES} ${MPI_C_LINK_OPTIONS})

elseif( mpi STREQUAL "OFF" )

   message( "Compiling without MPI." )
   target_include_directories(mdi PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/STUBS_MPI/)

else()

   message( FATAL_ERROR "Value of mpi (${mpi}) not recognized. Accepted values are: ON; OFF." )

endif()

# Include and link to Python
if( Python_Development_FOUND )

   target_include_directories(mdi PRIVATE ${Python_INCLUDE_DIRS})

   if( mdi_Python_LIMITED_API_VALUE )

      # Compile against the Python limited API, and link to the version
      # independent Python library (libpython3.so), which forwards to the
      # stable ABI of whichever Python 3 version is installed
      target_compile_definitions(mdi PRIVATE Py_LIMITED_API=${mdi_Python_LIMITED_API_VALUE})
      get_filename_component(mdi_Python_LIBRARY_DIR "${Python_LIBRARY_RELEASE}" DIRECTORY)
      find_library(MDI_Python_STABLE_ABI_LIBRARY NAMES python3
         HINTS ${mdi_Python_LIBRARY_DIR} ${Python_LIBRARY_DIRS} NO_DEFAULT_PATH)
      mark_as_advanced(MDI_Python_STABLE_ABI_LIBRARY)
      if( MDI_Python_STABLE_ABI_LIBRARY )
         message( STATUS "Compiling Python plugin support for the Python ${MDI_Python_LIMITED_API} limited API, linking to ${MDI_Python_STABLE_ABI_LIBRARY}" )
         target_link_libraries(mdi PRIVATE ${MDI_Python_STABLE_ABI_LIBRARY})
      else()
         # e.g. macOS, which has no libpython3.dylib
         message( WARNING "No version independent Python library (python3) found next to ${Python_LIBRARY_RELEASE}.  Linking to it instead, so the MDI Library will only work with Python ${Python_VERSION_MAJOR}.${Python_VERSION_MINOR}." )
         target_link_libraries(mdi PRIVATE ${Python_LIBRARIES})
      endif()

   else()

      target_link_libraries(mdi PRIVATE ${Python_LIBRARIES})

   endif()

else()

   target_include_directories(mdi PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/STUBS_Python/)

endif()

set(MDI_INSTALL_INCLUDEDIR ${CMAKE_INSTALL_INCLUDEDIR})
set(MDI_INSTALL_LIBDIR     ${CMAKE_INSTALL_LIBDIR})
set(MDI_INSTALL_BINDIR     ${CMAKE_INSTALL_BINDIR})

# Do any Python-specific work
if( use_Python )

   if( libtype STREQUAL "STATIC" )
      if( NOT language )
         message( WARNING "STATIC builds are not compatible with Python." )
      else()
         message( FATAL_ERROR "STATIC builds are not compatible with Python." )
      endif()
   endif()

   configure_file(${CMAKE_CURRENT_SOURCE_DIR}/mdi.py ${CMAKE_CURRENT_BINARY_DIR}/mdi.py COPYONLY)
   configure_file(${CMAKE_CURRENT_SOURCE_DIR}/__init__.py ${CMAKE_CURRENT_BINARY_DIR}/__init__.py COPYONLY)

   # Write the name of the mdi library, for use by mdi.py
   if( python_package )
      if( WIN32 )
         file(GENERATE
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/mdi_name
	    CONTENT "${CMAKE_INSTALL_PREFIX}/${CMAKE_INSTALL_BINDIR}/$<TARGET_FILE_NAME:mdi>"
         )
      else()
         file(GENERATE
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/mdi_name
            CONTENT "${CMAKE_INSTALL_PREFIX}/${CMAKE_INSTALL_LIBDIR}/$<TARGET_FILE_NAME:mdi>"
         )
      endif()
   else()
      file(GENERATE
         OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/mdi_name
         CONTENT $<TARGET_FILE_NAME:mdi>
      )
   endif()

endif()

#copy the mdi.h header file into the binary directory
configure_file(${CMAKE_CURRENT_SOURCE_DIR}/mdi.h ${CMAKE_CURRENT_BINARY_DIR}/mdi.h COPYONLY)




# ----------------------------------------------------------------------------------------------------
# Install

set(PN ${PROJECT_NAME})

# Determine where the files should be installed
if( python_package STREQUAL "ON" )

    execute_process(
        COMMAND python -c "import sysconfig; print(sysconfig.get_path('platlib'))"
        OUTPUT_VARIABLE _site_packages
        OUTPUT_STRIP_TRAILING_WHITESPACE
    )
    set(PYTHON_SITE_PACKAGES "${_site_packages}" CACHE PATH INTERNAL)
    unset(_site_packages)

endif()

# Set the RPATH
set(CMAKE_INSTALL_RPATH_USE_LINK_PATH TRUE)
if(APPLE)
  set(CMAKE_INSTALL_RPATH "\@loader_path/../lib")
elseif(UNIX)
  set(CMAKE_INSTALL_RPATH "\$ORIGIN/../lib")
endif()

# Perform the installation
install(FILES ${CMAKE_CURRENT_BINARY_DIR}/mdi.h
        DESTINATION ${MDI_INSTALL_INCLUDEDIR})
if( use_Fortran )
install(CODE "
  # Check for both lowercase and uppercase versions of the file
  if(EXISTS \"${CMAKE_CURRENT_BINARY_DIR}/mdi.mod\")
    file(INSTALL \"${CMAKE_CURRENT_BINARY_DIR}/mdi.mod\" DESTINATION \"${CMAKE_INSTALL_PREFIX}/${MDI_INSTALL_INCLUDEDIR}\")
  elseif(EXISTS \"${CMAKE_CURRENT_BINARY_DIR}/MDI.mod\")
    file(INSTALL \"${CMAKE_CURRENT_BINARY_DIR}/MDI.mod\" DESTINATION \"${CMAKE_INSTALL_PREFIX}/${MDI_INSTALL_INCLUDEDIR}\")
  else()
    message(FATAL_ERROR \"Fortran module file not found\")
  endif()
")
endif()
if( use_Python )
  if( python_package STREQUAL "ON" )
    install(FILES ${CMAKE_CURRENT_BINARY_DIR}/mdi.py
                  ${CMAKE_CURRENT_BINARY_DIR}/mdi_name
                  ${CMAKE_CURRENT_BINARY_DIR}/__init__.py
            DESTINATION ${PYTHON_SITE_PACKAGES}/mdi)
  else()
    install(FILES ${CMAKE_CURRENT_BINARY_DIR}/mdi.py
                  ${CMAKE_CURRENT_BINARY_DIR}/mdi_name
                  ${CMAKE_CURRENT_BINARY_DIR}/__init__.py
            DESTINATION ${MDI_INSTALL_LIBDIR})
  endif()
endif()

install(TARGETS mdi
        EXPORT "${PN}Targets"
        RUNTIME DESTINATION ${MDI_INSTALL_BINDIR}
        LIBRARY DESTINATION ${MDI_INSTALL_LIBDIR}
        ARCHIVE DESTINATION ${MDI_INSTALL_LIBDIR})

# Provide support for packages
set(CMAKECONFIG_INSTALL_DIR "share/cmake/${PN}")
configure_package_config_file("${CMAKE_CURRENT_SOURCE_DIR}/../cmake/${PN}Config.cmake.in"
                              "${CMAKE_CURRENT_BINARY_DIR}/${PN}Config.cmake"
                              INSTALL_DESTINATION ${CMAKECONFIG_INSTALL_DIR})
write_basic_package_version_file(${CMAKE_CURRENT_BINARY_DIR}/${PN}ConfigVersion.cmake
                                 VERSION ${${PN}_VERSION}
                                 COMPATIBILITY AnyNewerVersion)
install(FILES ${CMAKE_CURRENT_BINARY_DIR}/${PN}Config.cmake
              ${CMAKE_CURRENT_BINARY_DIR}/${PN}ConfigVersion.cmake
        DESTINATION ${CMAKECONFIG_INSTALL_DIR})
install(EXPORT "${PN}Targets"
        NAMESPACE "${PN}::"
        DESTINATION ${CMAKECONFIG_INSTALL_DIR})
