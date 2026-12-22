# Reos licence GPL version 2
set(QT_LRELEASE_EXECUTABLE Qt6::lrelease)

SET(REOS_CORE_SOURCES
  reosapplication.cpp
  reosencodedelement.cpp
  reosmemoryraster.cpp
  reosmodule.cpp
  reoscoremodule.cpp
  reossettings.cpp
  reosversion.cpp
  reosexception.cpp
  reosparameter.cpp
  reosstyleregistery.cpp
  reoscalculationcontext.cpp
  reosremoteinformation.cpp

  GIS/reostestrenderedobject.cpp
  GIS/reosdigitalelevationmodel.cpp
  GIS/reosgisengine.cpp
  GIS/reosmapextent.cpp
  GIS/reosexporttovectorfile.cpp
  GIS/reosgeometrycomplex.cpp
  GIS/reospolygonsclassified.cpp
  GIS/reospolylinesstructure.cpp
  GIS/reospolygonwatershed.cpp
  GIS/reosmesh.cpp
  GIS/reosnetcdfutils.cpp
  GIS/reostopographycollection.cpp
  GIS/reosrenderedobject.cpp
  GIS/reos3dmapsettings.cpp
  GIS/reosgdalutils.cpp
  GIS/reosrenderersettings.cpp
  GIS/reoshdf5.cpp
  GIS/private/reosdigitalelevationmodel_p.cpp
  GIS/private/reosgeometrycomplex_p.cpp
  GIS/private/reospolygonstructure_p.cpp
  GIS/private/reospolylinesstructure_p.cpp
  GIS/private/reospolygonwatershed_p.cpp
  GIS/private/reosmesh_p.cpp
  GIS/private/reosmeshrenderer_p.cpp
  GIS/private/reosmeshdataprovider_p.cpp
  GIS/private/reostopographycollection_p.cpp
  GIS/private/reosrenderersettings_p.cpp
  GIS/private/reosgriddedrainfallrenderer_p.cpp

  process/reosprocess.cpp

  raster/reosrasterfilling.cpp
  raster/reosrasterline.cpp
  raster/reosrastertrace.cpp
  raster/reosrasterwatershed.cpp
  raster/reosrastercompressed.cpp
  raster/reosrasterdistancearea.cpp


  utils/reosgeometryutils.cpp
  
  watershed/reoswatershed.cpp
  watershed/reoswatersheddelineating.cpp
  watershed/reoswatershedtree.cpp
  watershed/reoswatershedmodule.cpp
  watershed/reosconcentrationtimecalculation.cpp
  watershed/reosmeteorologicmodel.cpp
  watershed/reosrunoffmodel.cpp
  watershed/reostransferfunction.cpp

  rainfall/reosrainfallitem.cpp
  rainfall/reosrainfallmodel.cpp
  rainfall/reosidfcurves.cpp
  rainfall/reossyntheticrainfall.cpp
  rainfall/reosrainfallregistery.cpp
  rainfall/reosgriddedrainitem.cpp
  rainfall/reosseriesrainfall.cpp

  quantity/reosarea.cpp
  quantity/reosduration.cpp

  data/reostimeseries.cpp
  data/reostimeseriesprovider.cpp
  data/reostextfiledata.cpp
  data/reosdataobject.cpp
  data/reosdataprovider.cpp
  data/reostimeseriesgroup.cpp
  data/reosgriddeddata.cpp
  data/reosgriddedrainfallprovider.cpp
  data/reosdataupdater.cpp
  data/reosgriddeddata.cpp

  hydrograph/reoshydrograph.cpp
  hydrograph/reoshydrographsource.cpp
  hydrograph/reoshydrographrouting.cpp

  hydraulicNetwork/reoshydraulicscheme.cpp
  hydraulicNetwork/reoshydrauliclink.cpp
  hydraulicNetwork/reoshydraulicnode.cpp
  hydraulicNetwork/reoshydraulicnetwork.cpp
  hydraulicNetwork/reoshydraulicstructure2d.cpp
  hydraulicNetwork/reoshydraulicstructureboundarycondition.cpp
  hydraulicNetwork/reoshydraulicelementmodel.cpp
  hydraulicNetwork/reostimewindowsettings.cpp
  hydraulicNetwork/reosstructureimporter.cpp
  hydraulicNetwork/simulation/reoshydraulicsimulation.cpp
  hydraulicNetwork/simulation/reoshydraulicsimulationresults.cpp
  hydraulicNetwork/simulation/reoshydraulicstructureprofile.cpp

  mesh/reosmeshgenerator.cpp
  mesh/reosmeshdatasetsource.cpp

  network/reosnetworkaccessmanager.cpp
)

IF(WITH_HYDRAULIC_MODEL_SUPPORT)
    SET(REOS_CORE_SOURCES
        ${REOS_CORE_SOURCES}
         mesh/gmsh/reosgmshgenerator.cpp
      )
ENDIF(WITH_HYDRAULIC_MODEL_SUPPORT)

SET(REOS_CORE_HEADERS
    reos.h
    reoscore.h
    reosapplication.h
    reosencodedelement.h
    reosmemoryraster.h
    reosmodule.h
    reoscoremodule.h
    reossettings.h
    reosversion.h
    reosexception.h
    reosparameter.h
    reosstyleregistery.h
    reoscalculationcontext.h
    reosremoteinformation.h

    GIS/reostestrenderedobject.h
    GIS/reosdigitalelevationmodel.h
    GIS/reosgisengine.h
    GIS/reosmapextent.h
    GIS/reosexporttovectorfile.h
    GIS/reosgeometrycomplex.h
    GIS/reospolygonsclassified.h
    GIS/reospolylinesstructure.h
    GIS/reospolygonwatershed.h
    GIS/reosmesh.h
    GIS/reosnetcdfutils.h
    GIS/reostopographycollection.h
    GIS/reosrenderedobject.h
    GIS/reos3dmapsettings.h
    GIS/reosrenderersettings.h
    GIS/reosgdalutils.h
    GIS/reoshdf5.h

    process/reosprocess.h

    raster/reosrasterfilling.h
    raster/reosrasterline.h
    raster/reosrastertrace.h
    raster/reosrasterwatershed.h
    raster/reosrastercompressed.h
    raster/reosrasterdistancearea.h


    utils/reosgeometryutils.h

    watershed/reoswatershed.h
    watershed/reoswatersheddelineating.h
    watershed/reoswatershedtree.h
    watershed/reoswatershedmodule.h
    watershed/reosconcentrationtimecalculation.h
    watershed/reosmeteorologicmodel.h
    watershed/reosrunoffmodel.h
    watershed/reostransferfunction.h

    rainfall/reosrainfallitem.h
    rainfall/reosrainfallmodel.h
    rainfall/reosidfcurves.h
    rainfall/reossyntheticrainfall.h
    rainfall/reosrainfallregistery.h
    rainfall/reosgriddedrainitem.h
    rainfall/reosseriesrainfall.h

    quantity/reosarea.h
    quantity/reosduration.h

    data/reostimeseries.h
    data/reostimeseriesprovider.h
    data/reostextfiledata.h
    data/reosdataobject.h
    data/reosdataprovider.h
    data/reostimeseriesgroup.h
    data/reosgriddeddata.h
    data/reosgriddedrainfallprovider.h
    data/reosdataupdater.h
    data/reosgriddeddata.h

    hydrograph/reoshydrograph.h
    hydrograph/reoshydrographsource.h
    hydrograph/reoshydrographrouting.h

    hydraulicNetwork/reoshydraulicscheme.h
    hydraulicNetwork/reoshydrauliclink.h
    hydraulicNetwork/reoshydraulicnode.h
    hydraulicNetwork/reoshydraulicnetwork.h
    hydraulicNetwork/reoshydraulicstructure2d.h
    hydraulicNetwork/reoshydraulicelementmodel.h
    hydraulicNetwork/reoshydraulicstructureboundarycondition.h
    hydraulicNetwork/reostimewindowsettings.h
    hydraulicNetwork/reosstructureimporter.h
    hydraulicNetwork/simulation/reoshydraulicsimulation.h
    hydraulicNetwork/simulation/reoshydraulicsimulationresults.h
    hydraulicNetwork/simulation/reoshydraulicstructureprofile.h

    mesh/reosmeshgenerator.h
    mesh/reosmeshdatasetsource.h
    network/reosnetworkaccessmanager.h
)

IF(WITH_HYDRAULIC_MODEL_SUPPORT)
    SET(REOS_CORE_HEADERS
        ${REOS_CORE_HEADERS}
         mesh/gmsh/reosgmshgenerator.h
      )
ENDIF(WITH_HYDRAULIC_MODEL_SUPPORT)

SET(REOS_CORE_HDRS_PRIVATE
    GIS/private/reosdigitalelevationmodel_p.h
    GIS/private/reosgeometrycomplex_p.h
    GIS/private/reospolylinesstructure_p.h
    GIS/private/reospolygonstructure_p.h
    GIS/private/reosmesh_p.h
    GIS/private/reosmeshrenderer_p.h
    GIS/private/reosmeshdataprovider_p.h
    GIS/private/reostopographycollection_p.h
    GIS/private/reosrenderersettings_p.h
    GIS/private/reosgriddedrainfallrenderer_p.h
    )

SET(IMAGE_RCCS ${CMAKE_SOURCE_DIR}/images/images.qrc
               ${CMAKE_SOURCE_DIR}/images/cursors/cursors.qrc
               ${CMAKE_SOURCE_DIR}/images/formulas/formulas.qrc
               ${CMAKE_SOURCE_DIR}/images/flags/flags.qrc)

SET(CREDITS_RCCS ${CMAKE_SOURCE_DIR}/credits/credits.qrc
                 ${CMAKE_SOURCE_DIR}/credits/logos/logos.qrc)

set(REOS_CORE_SOURCES ${REOS_CORE_SOURCES}
  ${CMAKE_SOURCE_DIR}/external/poly2tri/common/shapes.cc
  ${CMAKE_SOURCE_DIR}/external/poly2tri/sweep/advancing_front.cc
  ${CMAKE_SOURCE_DIR}/external/poly2tri/sweep/cdt.cc
  ${CMAKE_SOURCE_DIR}/external/poly2tri/sweep/sweep_context.cc
  ${CMAKE_SOURCE_DIR}/external/poly2tri/sweep/sweep.cc
)

SET(REOS_CORE_LIBS ${REOS_CORE_LIBS} reosCore)
ADD_LIBRARY(reosCore SHARED
    ${REOS_CORE_SOURCES}
    ${REOS_CORE_HEADERS}
    ${REOS_CORE_HDRS_PRIVATE}
    ${IMAGE_RCCS}
    ${CREDITS_RCCS}
)

set_target_properties(reosCore
    PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${REOS_OUTPUT_DIRECTORY}$<0:>
    LIBRARY_OUTPUT_DIRECTORY ${REOS_OUTPUT_DIRECTORY}$<0:>
    RUNTIME_OUTPUT_DIRECTORY ${REOS_OUTPUT_DIRECTORY}$<0:>
    )
  
IF (MSVC)
  add_compile_definitions(_USE_MATH_DEFINES)
ENDIF (MSVC)

IF(WIN32)
  INSTALL(TARGETS reosCore RUNTIME DESTINATION bin)
ELSE(WIN32)
  INSTALL(TARGETS reosCore LIBRARY DESTINATION lib)
ENDIF(WIN32)


TARGET_INCLUDE_DIRECTORIES(reosCore
    PUBLIC
    $<INSTALL_INTERFACE:include>
    PRIVATE
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}>
    $<BUILD_INTERFACE:${CMAKE_BINARY_DIR}>
  )

TARGET_LINK_LIBRARIES(reosCore PUBLIC
        ${Qt6Xml_LIBRARIES}
        ${Qt6Core_LIBRARIES}
        ${Qt6Gui_LIBRARIES}
        ${Qt6Widgets_LIBRARIES}
        ${Qt6Svg_LIBRARIES}
        ${Qt6PrintSupport_LIBRARIES}
        ${Qt6Network_LIBRARIES}
        ${Qt6Sql_LIBRARIES}
        ${Qt6Concurrent_LIBRARIES}
        ${QGIS_CORE_LIB}
        ${QGIS_ANALYSIS_LIB}
        ${NETCDF_LIBRARY}
)

IF(WITH_3D)
    TARGET_LINK_LIBRARIES(reosCore PUBLIC ${QGIS_3D_LIB})
ENDIF(WITH_3D)

IF(WITH_HYDRAULIC_MODEL_SUPPORT)
    TARGET_LINK_LIBRARIES(reosCore PUBLIC ${GMSH_LIB})
ENDIF(WITH_HYDRAULIC_MODEL_SUPPORT)

TARGET_INCLUDE_DIRECTORIES(reosCore SYSTEM PUBLIC
  ${QCA_INCLUDE_DIR})

IF(GDAL_FOUND)
    TARGET_INCLUDE_DIRECTORIES(reosCore PUBLIC ${GDAL_INCLUDE_DIR})
    TARGET_LINK_LIBRARIES(reosCore PUBLIC ${GDAL_LIBRARY} )
ENDIF(GDAL_FOUND)

FIND_PACKAGE(HDF5 REQUIRED)
if(MSVC)
  # HDF5 with enabled thread safety (HDF5_ENABLE_THREADSAFE=ON) on Windows needs Threads::Threads
  find_package(Threads)
endif()

IF(HDF5_FOUND)
  TARGET_INCLUDE_DIRECTORIES(reosCore PUBLIC ${HDF5_INCLUDE_DIRS})
  TARGET_LINK_LIBRARIES(reosCore PUBLIC ${HDF5_C_LIBRARIES} )
  ADD_DEFINITIONS(${HDF5_DEFINITIONS})
ENDIF(HDF5_FOUND)

IF(NETCDF_FOUND)
  TARGET_INCLUDE_DIRECTORIES(reosCore PUBLIC ${NETCDF_INCLUDE_DIR})
  TARGET_LINK_LIBRARIES(reosCore PUBLIC ${NETCDF_LIBRARY} )
  ADD_DEFINITIONS(${HDF5_DEFINITIONS})
ENDIF(NETCDF_FOUND)
TARGET_INCLUDE_DIRECTORIES(reosCore PRIVATE ${NETCDF_INCLUDE_DIR})


TARGET_INCLUDE_DIRECTORIES( reosCore PUBLIC
    ${CMAKE_SOURCE_DIR}/src/core
    ${CMAKE_SOURCE_DIR}/src/core/data
    ${CMAKE_SOURCE_DIR}/src/core/GIS
    ${CMAKE_SOURCE_DIR}/src/core/hydrograph
    ${CMAKE_SOURCE_DIR}/src/core/GIS/private
    ${CMAKE_SOURCE_DIR}/src/core/process
    ${CMAKE_SOURCE_DIR}/src/core/quantity
    ${CMAKE_SOURCE_DIR}/src/core/utils
    ${CMAKE_SOURCE_DIR}/src/core/rainfall
    ${CMAKE_SOURCE_DIR}/src/core/raster
    ${CMAKE_SOURCE_DIR}/src/core/watershed
    ${CMAKE_SOURCE_DIR}/src/core/hydrograph
    ${CMAKE_SOURCE_DIR}/src/core/hydraulicNetwork
    ${CMAKE_SOURCE_DIR}/src/core/hydraulicNetwork/simulation
    ${CMAKE_SOURCE_DIR}/src/core/mesh
    ${CMAKE_SOURCE_DIR}/src/core/network
)

INCLUDE_DIRECTORIES(
    ${QGIS_INCLUDE_DIR}
)

IF(WITH_HYDRAULIC_MODEL_SUPPORT)
    INCLUDE_DIRECTORIES(
        ${GMSH_INCLUDE_DIR}
    )
TARGET_INCLUDE_DIRECTORIES( reosCore PUBLIC
    ${CMAKE_SOURCE_DIR}/src/core/gmsh
)
ENDIF(WITH_HYDRAULIC_MODEL_SUPPORT)

include_directories(${CMAKE_SOURCE_DIR}/external/poly2tri)

ADD_DEFINITIONS(-DQGIS_PLUGINS="${QGIS_PROVIDERS_PATH}")
ADD_DEFINITIONS(-DQGIS_PREFIX="${QGIS_PREFIX}")


