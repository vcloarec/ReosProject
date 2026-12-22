/***************************************************************************
                      test_telemac.cpp
                     --------------------------------------
Date                 : 04-08-2023
Copyright            : (C) 2020 by Vincent Cloarec
email                : vcloarec at gmail dot com
 ***************************************************************************
 *                                                                         *
 *   This program is free software; you can redistribute it and/or modify  *
 *   it under the terms of the GNU General Public License as published by  *
 *   the Free Software Foundation; either version 2 of the License, or     *
 *   (at your option) any later version.                                   *
 *                                                                         *
 ***************************************************************************/
#include <algorithm>
#include <filesystem>
#include <QObject>
#include <QtTest/QtTest>
#include <QTimeZone>

#include "reosapplication.h"
#include "reoscoremodule.h"
#include "reoshydraulicscheme.h"
#include "reoshydraulicstructure2d.h"
#include "reoshydraulicstructureboundarycondition.h"
#include "reosparameter.h"
#include "reossettings.h"
#include "reostimeseries.h"
#include "reosduration.h"

#include "reostelemac2dsimulation.h"
#include "reostelemacsteeringfile.h"
#include "reostelemacstructureimportersource.h"
#include "reostelemacboundaries.h"
#include "reosselafin.h"

#include "reos_testutils.h"

class ReosTelemacTesting : public QObject
{
    Q_OBJECT

  private slots:
    void initTestCase();
    void cleanupTestCase();

    void reosSelafin();

    void steeringFileBridge();
    void sterringFileRivArt();

    void telemacBoundaries();
    void telemacBoundariesWithHoles();

    void buildStructure();

    void importStructureBridge();
    void importStructureWithHoles();

  private:
    ReosCoreModule *coreModule;
    QTemporaryDir projectDir;
};

void ReosTelemacTesting::initTestCase()
{
  int argc = 0;
  QVERIFY( !ReosApplication::initializationReos( argc, nullptr, "reos_tests" ) );
  coreModule = new ReosCoreModule( this );
  // To avoid shared library/Qt meta-object duplication issue, we replace the Telemac engine factory loaded from plugin with the build in place one.
  ReosSimulationEngineRegistery::instance()->registerEngineFactory( new ReosTelemac2DSimulationEngineFactory() );
  coreModule->gisEngine()->setCrs( ReosGisEngine::crsFromEPSG( 32620 ) );
  ReosTelemac2DSimulationEngineFactory::initializeSettingsStatic();

#ifdef _WIN32
  ReosSettings settings;
  settings.setValue( QStringLiteral( "/engine/telemac/cpu-usage-count" ), 1 );
  settings.setValue( QStringLiteral( "/engine/telemac/telemac-configuration" ), QStringLiteral( "win_no_mpi" ) );
#endif
}

void ReosTelemacTesting::cleanupTestCase()
{}

void ReosTelemacTesting::reosSelafin()
{
  QString filePath( testFile( "/telemac/bridge/geo_bridge.slf" ) );
  QList<int> ipobo;
  bool ok;
  ReosMeshFrameData mesh = ReosSelafin::loadMeshFrame( filePath, ipobo, ok );
  QVERIFY( ok );
  QVERIFY( mesh.hasZ );
  int verticesCount = mesh.vertexCoordinates.size() / 3;

  QCOMPARE( verticesCount, 2626 );
  for ( int i = 0; i < verticesCount; ++i )
  {
    mesh.vertexCoordinates[2 + i * 3] = 12.0;
  }
  mesh.hasZ = true;
  std::unique_ptr<ReosMesh> newMesh( ReosMesh::createMeshFrame( QString() ) );
  newMesh->generateMesh( mesh );

  QString writeFilePath( tempFile( QStringLiteral( "write_geo_bridge.slf" ) ) );
  QVERIFY( ReosSelafin::writeMeshFrame( writeFilePath, newMesh.get(), ipobo ) );

  QList<int> ipobo_2;
  ReosMeshFrameData newMeshData = ReosSelafin::loadMeshFrame( writeFilePath, ipobo_2, ok );
  QVERIFY( ok );

  QCOMPARE( mesh.facesIndexes, newMeshData.facesIndexes );
  QCOMPARE( mesh.boundaryVertices, newMeshData.boundaryVertices );
  QCOMPARE( mesh.holesVertices, newMeshData.holesVertices );
  QCOMPARE( mesh.vertexCoordinates, newMeshData.vertexCoordinates );
  QVERIFY( newMeshData.hasZ );

  filePath = testFile( "/telemac/donau/geo_donau.slf" );

  QMap<double, QList<double>> variableValues = ReosSelafin::loadVariable( filePath, QStringLiteral( "BOTTOM FRICTION" ), ok );
  QVERIFY( ok );
  QCOMPARE( variableValues.count(), 1 );
  QVERIFY( variableValues.contains( 352000.0 ) );
  QCOMPARE( variableValues.values().at( 0 ).count(), 47543 );

  QMap< double, QList<QList<QPolygonF>>> polygonided = ReosSelafin::polygonizeMesh( filePath, QStringLiteral( "BOTTOM FRICTION" ), 0, ok );
}


void ReosTelemacTesting::steeringFileBridge()
{
  ReosTelemacSteeringFile steeringFile( testFile( "/telemac/bridge/t2d_bridge.cas" ) );

  QCOMPARE( 106, steeringFile.lineCount() );
  QCOMPARE( 47, steeringFile.keyCount() );

  QCOMPARE( QStringLiteral( "geo_bridge.cli" ), steeringFile.boundaryFileName() );

  steeringFile.setKey( QStringLiteral( "BOUNDARY CONDITIONS FILE" ), QStringLiteral( "'geo_bridge2.cli'" ) );
  QCOMPARE( 106, steeringFile.lineCount() );
  QCOMPARE( 47, steeringFile.keyCount() );

  steeringFile.setKey( QStringLiteral( "DUMMY_KEY" ), QStringLiteral( "XXXXX" ) );

  QCOMPARE( 107, steeringFile.lineCount() );
  QCOMPARE( 48, steeringFile.keyCount() );

  QString newSteeringFilePath = tempFile( "new_steering_file.cas" );
  steeringFile.save( newSteeringFilePath );

  ReosTelemacSteeringFile steeringFile_2( newSteeringFilePath );
  QCOMPARE( 107, steeringFile_2.lineCount() );
  QCOMPARE( 48, steeringFile_2.keyCount() );
  QCOMPARE( QStringLiteral( "geo_bridge2.cli" ), steeringFile_2.boundaryFileName() );
  QCOMPARE( QStringLiteral( "XXXXX" ), steeringFile_2.value( QStringLiteral( "DUMMY_KEY" ) ) );
}

void ReosTelemacTesting::sterringFileRivArt()
{
  ReosTelemacSteeringFile steeringFile( testFile( "/telemac/riv_art/t2d_riv_art.cas" ) );

  QCOMPARE( 99, steeringFile.lineCount() );
  QCOMPARE( 49, steeringFile.keyCount() );

  QCOMPARE( QStringLiteral( "geo_t2d_riv_art.cli" ), steeringFile.boundaryFileName() );
  QCOMPARE( QStringLiteral( "geo_t2d_riv_art.slf" ), steeringFile.geomFileName() );
  QCOMPARE( QStringLiteral( "'user_fortran'" ), steeringFile.value( QStringLiteral( "FORTRAN FILE" ) ) );
  QCOMPARE( QStringLiteral( "0.02" ), steeringFile.value( QStringLiteral( "TIME STEP" ) ) );
  QCOMPARE( QStringLiteral( "35000" ), steeringFile.value( QStringLiteral( "NUMBER OF TIME STEPS" ) ) );
  QCOMPARE( QStringLiteral( "0.45 ; 0." ), steeringFile.value( QStringLiteral( "PRESCRIBED ELEVATIONS" ) ) );
  QCOMPARE( QStringLiteral( "0. ; 0.0306" ), steeringFile.value( QStringLiteral( "PRESCRIBED FLOWRATES" ) ) );
  QCOMPARE( QStringLiteral( "4" ), steeringFile.value( QStringLiteral( "NUMBER OF TRACERS" ) ) );
  QVERIFY( steeringFile.value( QStringLiteral( "NAMES OF TRACERS" ) ).contains( QStringLiteral( "TRACER 4" ) ) );
  QCOMPARE( QStringLiteral( "0.;0.;0.;0." ), steeringFile.value( QStringLiteral( "INITIAL VALUES OF TRACERS" ) ) );
  QCOMPARE( QStringLiteral( "1" ), steeringFile.value( QStringLiteral( "SOLVER" ) ) );
  QCOMPARE( QStringLiteral( "1156" ), steeringFile.value( QStringLiteral( "MAXIMUM NUMBER OF DROGUES" ) ) );
  QCOMPARE( QStringLiteral( "2" ), steeringFile.value( QStringLiteral( "OPTION FOR THE DIFFUSION OF TRACERS" ) ) );
}

void ReosTelemacTesting::telemacBoundaries()
{
  ReosCoreModule::Message message;
  std::unique_ptr<ReosMesh> mesh( ReosMesh::createMeshFrameFromFile( testFile( "/telemac/bridge/geo_bridge.slf" ), QString(), message ) );
  ReosTelemacBoundaries boundaries( mesh.get(), testFile( "/telemac/bridge/geo_bridge.cli" ) );

  QCOMPARE( 250, boundaries.boundaryVertexCount() );
  QCOMPARE( QPolygonF( { QPointF( 0.0, 0.0 ), QPointF( 1000.0, 0.0 ), QPointF( 1000.0, 250.0 ), QPointF( 0.0, 250.0 ) } ), boundaries.envelop() );
  QCOMPARE( boundaries.holes().count(), 0 );

  QCOMPARE( boundaries.boundaryConditionTypes().count(), 2 );
  QCOMPARE( boundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QCOMPARE( boundaries.boundaryConditionTypes().at( 1 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( boundaries.liquidDomainSegmentIndex().count(), 2 );
  QCOMPARE( boundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 1 } ) );
  QCOMPARE( boundaries.liquidDomainSegmentIndex().at( 1 ), QList<int>( { 3 } ) );

  ReosTelemacLiquidBoundaries liquidBoundaries( testFile( "/telemac/bridge/t2d_bridge.liq" ) );

  ReosTelemacLiquidBoundaries::TelemacLiquidBoundary *bcInputFlow = liquidBoundaries.boundaryCondition( 1, ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QVERIFY( !bcInputFlow );
  bcInputFlow = liquidBoundaries.boundaryCondition( 2, ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QVERIFY( bcInputFlow );
  QCOMPARE( bcInputFlow->rank, 2 );
  QCOMPARE( bcInputFlow->type, ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( bcInputFlow->time.count(), 7 );
  QCOMPARE( bcInputFlow->value.count(), 7 );

  QCOMPARE( bcInputFlow->time.at( 0 ), 0.0 );
  QCOMPARE( bcInputFlow->value.at( 0 ), 0.0 );

  QCOMPARE( bcInputFlow->time.at( 1 ), 100.0 );
  QCOMPARE( bcInputFlow->value.at( 1 ), 20.0 );

  QCOMPARE( bcInputFlow->time.at( 2 ), 6100.0 );
  QCOMPARE( bcInputFlow->value.at( 2 ), 20.0 );

  QCOMPARE( bcInputFlow->time.at( 3 ), 6600.0 );
  QCOMPARE( bcInputFlow->value.at( 3 ), 120.0 );

  QCOMPARE( bcInputFlow->time.at( 4 ), 17600.0 );
  QCOMPARE( bcInputFlow->value.at( 4 ), 120.0 );

  QCOMPARE( bcInputFlow->time.at( 5 ), 18200.0 );
  QCOMPARE( bcInputFlow->value.at( 5 ), 20.0 );

  QCOMPARE( bcInputFlow->time.at( 6 ), 90000 );
  QCOMPARE( bcInputFlow->value.at( 6 ), 20.0 );

  liquidBoundaries = ReosTelemacLiquidBoundaries( testFile( "/telemac/estimation/t2d_estimation.qsl" ) );

  bcInputFlow = liquidBoundaries.boundaryCondition( 1, ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QVERIFY( !bcInputFlow );
  bcInputFlow = liquidBoundaries.boundaryCondition( 2, ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QVERIFY( bcInputFlow );
  QCOMPARE( bcInputFlow->rank, 2 );
  QCOMPARE( bcInputFlow->type, ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( bcInputFlow->time.count(), 4 );
  QCOMPARE( bcInputFlow->value.count(), 4 );

  QCOMPARE( bcInputFlow->time.at( 0 ), 0.0 );
  QCOMPARE( bcInputFlow->value.at( 0 ), 1.0 );

  QCOMPARE( bcInputFlow->time.at( 1 ), 20.0 );
  QCOMPARE( bcInputFlow->value.at( 1 ), 50.0 );

  QCOMPARE( bcInputFlow->time.at( 2 ), 10000.0 );
  QCOMPARE( bcInputFlow->value.at( 2 ), 50.0 );

  QCOMPARE( bcInputFlow->time.at( 3 ), 50000.0 );
  QCOMPARE( bcInputFlow->value.at( 3 ), 50.0 );


  ReosTelemacLiquidBoundaries::TelemacLiquidBoundary *bcLevel = liquidBoundaries.boundaryCondition( 2, ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QVERIFY( !bcLevel );
  bcLevel = liquidBoundaries.boundaryCondition( 1, ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QVERIFY( bcLevel );
  QCOMPARE( bcLevel->rank, 1 );
  QCOMPARE( bcLevel->type, ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QCOMPARE( bcLevel->time.count(), 4 );
  QCOMPARE( bcLevel->value.count(), 4 );

  QCOMPARE( bcLevel->time.at( 0 ), 0.0 );
  QCOMPARE( bcLevel->value.at( 0 ), 0.5 );

  QCOMPARE( bcLevel->time.at( 1 ), 20.0 );
  QCOMPARE( bcLevel->value.at( 1 ), 0.5 );

  QCOMPARE( bcLevel->time.at( 2 ), 10000.0 );
  QCOMPARE( bcLevel->value.at( 2 ), 0.5 );

  QCOMPARE( bcLevel->time.at( 3 ), 50000.0 );
  QCOMPARE( bcLevel->value.at( 3 ), 0.5 );

  std::unique_ptr<ReosMesh> estimationMesh( ReosMesh::createMeshFrameFromFile( testFile( "/telemac/estimation/geo_estimation.slf" ), QString(), message ) );
  ReosTelemacBoundaries solidBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/01_solid.cli" ) );

  QCOMPARE( 85, solidBoundaries.boundaryVertexCount() );
  QCOMPARE( QPolygonF( { QPointF( 0.0, 0.0 ), QPointF( 500.0, 0.0 ), QPointF( 500.0, 100.0 ), QPointF( 0.0, 100.0 ) } ), solidBoundaries.envelop() );
  QCOMPARE( solidBoundaries.holes().count(), 0 );
  QCOMPARE( solidBoundaries.boundaryConditionTypes().count(), 0 );
  QCOMPARE( solidBoundaries.liquidDomainSegmentIndex().count(), 0 );

  ReosTelemacBoundaries allFlowBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/02_all_flow.cli" ) );

  QCOMPARE( 85, allFlowBoundaries.boundaryVertexCount() );
  QCOMPARE( solidBoundaries.envelop(), allFlowBoundaries.envelop() );
  QCOMPARE( allFlowBoundaries.holes().count(), 0 );
  QCOMPARE( allFlowBoundaries.boundaryConditionTypes().count(), 1 );
  QCOMPARE( allFlowBoundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( allFlowBoundaries.liquidDomainSegmentIndex().count(), 1 );
  QList<int> flowSegments = allFlowBoundaries.liquidDomainSegmentIndex().at( 0 );
  QCOMPARE( flowSegments, QList<int>( { 0, 1, 2, 3 } ) );

  ReosTelemacBoundaries singleBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/03_single.cli" ) );

  QCOMPARE( 85, singleBoundaries.boundaryVertexCount() );
  QCOMPARE( QPolygonF( { QPointF( 0.0, 0.0 ), QPointF( 90.80537414550781, 0.0 ), QPointF( 200.24639892578125, 0.0 ),
                         QPointF( 500.0, 0.0 ), QPointF( 500.0, 100.0 ), QPointF( 0.0, 100.0 ) } ), singleBoundaries.envelop() );
  QCOMPARE( singleBoundaries.holes().count(), 0 );
  QCOMPARE( singleBoundaries.boundaryConditionTypes().count(), 1 );
  QCOMPARE( singleBoundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( singleBoundaries.liquidDomainSegmentIndex().count(), 1 );
  QCOMPARE( singleBoundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 1 } ) );

  ReosTelemacBoundaries singleWrapBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/04_single_wrap.cli" ) );

  QCOMPARE( 85, singleWrapBoundaries.boundaryVertexCount() );
  QCOMPARE( QPolygonF( { QPointF( 0.0, 0.0 ), QPointF( 49.99293518066406, 0.0 ), QPointF( 500.0, 0.0 ),
                         QPointF( 500.0, 100.0 ), QPointF( 0.0, 100.0 ), QPointF( 0.0, 60.0 ) } ), singleWrapBoundaries.envelop() );
  QCOMPARE( singleWrapBoundaries.holes().count(), 0 );
  QCOMPARE( singleWrapBoundaries.boundaryConditionTypes().count(), 1 );
  QCOMPARE( singleWrapBoundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( singleWrapBoundaries.liquidDomainSegmentIndex().count(), 1 );
  QCOMPARE( singleWrapBoundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 5, 0 } ) );

  ReosTelemacBoundaries twoBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/05_two.cli" ) );

  QCOMPARE( 85, twoBoundaries.boundaryVertexCount() );
  QCOMPARE( singleBoundaries.envelop(), twoBoundaries.envelop() );
  QCOMPARE( twoBoundaries.holes().count(), 0 );
  QCOMPARE( twoBoundaries.boundaryConditionTypes().count(), 2 );
  QCOMPARE( twoBoundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( twoBoundaries.boundaryConditionTypes().at( 1 ), ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QCOMPARE( twoBoundaries.liquidDomainSegmentIndex().count(), 2 );
  QCOMPARE( twoBoundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 1 } ) );
  QCOMPARE( twoBoundaries.liquidDomainSegmentIndex().at( 1 ), QList<int>( { 3 } ) );

  ReosTelemacBoundaries sameTypeBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/06_same_type.cli" ) );

  QCOMPARE( 85, sameTypeBoundaries.boundaryVertexCount() );
  QCOMPARE( twoBoundaries.envelop(), sameTypeBoundaries.envelop() );
  QCOMPARE( sameTypeBoundaries.holes().count(), 0 );
  QCOMPARE( sameTypeBoundaries.boundaryConditionTypes().count(), 2 );
  QCOMPARE( sameTypeBoundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( sameTypeBoundaries.boundaryConditionTypes().at( 1 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( sameTypeBoundaries.liquidDomainSegmentIndex().count(), 2 );
  QCOMPARE( sameTypeBoundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 1 } ) );
  QCOMPARE( sameTypeBoundaries.liquidDomainSegmentIndex().at( 1 ), QList<int>( { 3 } ) );

  ReosTelemacBoundaries startAtFirstBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/07_start_at_first.cli" ) );

  QCOMPARE( 85, startAtFirstBoundaries.boundaryVertexCount() );
  QCOMPARE( QPolygonF( { QPointF( 0.0, 0.0 ), QPointF( 90.80537414550781, 0.0 ), QPointF( 500.0, 0.0 ),
                         QPointF( 500.0, 100.0 ), QPointF( 0.0, 100.0 ) } ), startAtFirstBoundaries.envelop() );
  QCOMPARE( startAtFirstBoundaries.holes().count(), 0 );
  QCOMPARE( startAtFirstBoundaries.boundaryConditionTypes().count(), 2 );
  QCOMPARE( startAtFirstBoundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( startAtFirstBoundaries.boundaryConditionTypes().at( 1 ), ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QCOMPARE( startAtFirstBoundaries.liquidDomainSegmentIndex().count(), 2 );
  QCOMPARE( startAtFirstBoundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 0 } ) );
  QCOMPARE( startAtFirstBoundaries.liquidDomainSegmentIndex().at( 1 ), QList<int>( { 2 } ) );

  ReosTelemacBoundaries endAtFirstBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/08_end_at_first.cli" ) );

  QCOMPARE( 85, endAtFirstBoundaries.boundaryVertexCount() );
  QCOMPARE( solidBoundaries.envelop(), endAtFirstBoundaries.envelop() );
  QCOMPARE( endAtFirstBoundaries.holes().count(), 0 );
  QCOMPARE( endAtFirstBoundaries.boundaryConditionTypes().count(), 2 );
  QCOMPARE( endAtFirstBoundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QCOMPARE( endAtFirstBoundaries.boundaryConditionTypes().at( 1 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( endAtFirstBoundaries.liquidDomainSegmentIndex().count(), 2 );
  QCOMPARE( endAtFirstBoundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 1 } ) );
  QCOMPARE( endAtFirstBoundaries.liquidDomainSegmentIndex().at( 1 ), QList<int>( { 3 } ) );

  ReosTelemacBoundaries endAtLastBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/09_end_at_last.cli" ) );

  QCOMPARE( 85, endAtLastBoundaries.boundaryVertexCount() );
  QCOMPARE( QPolygonF( { QPointF( 0.0, 0.0 ), QPointF( 500.0, 0.0 ), QPointF( 500.0, 100.0 ),
                         QPointF( 0.0, 100.0 ), QPointF( 0.0, 10.0 ) } ), endAtLastBoundaries.envelop() );
  QCOMPARE( endAtLastBoundaries.holes().count(), 0 );
  QCOMPARE( endAtLastBoundaries.boundaryConditionTypes().count(), 2 );
  QCOMPARE( endAtLastBoundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QCOMPARE( endAtLastBoundaries.boundaryConditionTypes().at( 1 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( endAtLastBoundaries.liquidDomainSegmentIndex().count(), 2 );
  QCOMPARE( endAtLastBoundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 1 } ) );
  QCOMPARE( endAtLastBoundaries.liquidDomainSegmentIndex().at( 1 ), QList<int>( { 3 } ) );

  ReosTelemacBoundaries startAtLastBoundaries( estimationMesh.get(), testFile( "/telemac/boundaries/10_start_at_last.cli" ) );

  QCOMPARE( 85, startAtLastBoundaries.boundaryVertexCount() );
  QCOMPARE( QPolygonF( { QPointF( 0.0, 0.0 ), QPointF( 90.80537414550781, 0.0 ), QPointF( 500.0, 0.0 ),
                         QPointF( 500.0, 100.0 ), QPointF( 0.0, 100.0 ), QPointF( 0.0, 10.0 ) } ), startAtLastBoundaries.envelop() );
  QCOMPARE( startAtLastBoundaries.holes().count(), 0 );
  QCOMPARE( startAtLastBoundaries.boundaryConditionTypes().count(), 2 );
  QCOMPARE( startAtLastBoundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( startAtLastBoundaries.boundaryConditionTypes().at( 1 ), ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QCOMPARE( startAtLastBoundaries.liquidDomainSegmentIndex().count(), 2 );
  QCOMPARE( startAtLastBoundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 5, 0 } ) );
  QCOMPARE( startAtLastBoundaries.liquidDomainSegmentIndex().at( 1 ), QList<int>( { 2 } ) );

  // Contour vertices use one-based CLI rows. Segment indices use the simplified contour.
  using BoundaryType = ReosHydraulicStructureBoundaryCondition::Type;
  BoundaryType flow = BoundaryType::InputFlow;
  BoundaryType level = BoundaryType::OutputLevel;
  const QList<int> meshVertices = solidBoundaries.boundaryVertexIndexes();
  const auto checkBoundaries = [&]( const QString &fileName, const QList<int> &contourRows,
                                    const QList<BoundaryType> &types, const QList<QList<int>> &segments )
  {
    qInfo() << "Checking TELEMAC boundaries in" << fileName;
    ReosTelemacBoundaries actual( estimationMesh.get(), testFile( "/telemac/boundaries/" + fileName ) );
    QPolygonF expectedContour;
    for ( int row : contourRows )
      expectedContour.append( estimationMesh->vertexPosition( meshVertices.at( row - 1 ) ) );

    QVERIFY( actual.isValid() );
    QCOMPARE( actual.boundaryVertexCount(), 85 );
    QCOMPARE( actual.envelop(), expectedContour );
    QCOMPARE( actual.holes().count(), 0 );
    QCOMPARE( actual.boundaryConditionTypes(), types );
    QCOMPARE( actual.liquidDomainSegmentIndex(), segments );
  };
  checkBoundaries( "11_wrap.cli", { 1, 10, 42, 47, 76 }, { flow, level }, { { 4, 0 }, { 2 } } );
  checkBoundaries( "12_wrap_same_type.cli", { 1, 10, 42, 47, 76 }, { flow, flow }, { { 4, 0 }, { 2 } } );
  checkBoundaries( "13_wrap_three.cli", { 1, 5, 15, 23, 42, 47, 76, 80 }, { flow, level, flow }, { { 7, 0 }, { 2 }, { 4 } } );
  checkBoundaries( "14_wrap_level.cli", { 1, 5, 15, 23, 42, 47, 76, 80 }, { level, flow, level }, { { 7, 0 }, { 2 }, { 4 } } );
  checkBoundaries( "15_minimal.cli", { 1, 10, 11, 42, 43, 47, 76 }, { flow, level }, { { 1 }, { 3 } } );
  checkBoundaries( "16_minimal_first.cli", { 1, 2, 42, 43, 47, 76 }, { flow, level }, { { 0 }, { 2 } } );
  checkBoundaries( "17_minimal_last.cli", { 1, 42, 43, 47, 76, 84, 85 }, { level, flow }, { { 1 }, { 5 } } );
  checkBoundaries( "18_minimal_closure.cli", { 1, 42, 43, 47, 76, 85 }, { level, flow }, { { 1 }, { 5 } } );
  checkBoundaries( "19_two_solid_nodes.cli", { 1, 10, 20, 23, 30, 42, 47, 76 }, { flow, level }, { { 1 }, { 3 } } );

  // A segment joining different liquid types belongs to neither uniform boundary.
  checkBoundaries( "20_adjacent.cli", { 1, 10, 20, 21, 30, 42, 47, 76 }, { flow, level }, { { 1 }, { 3 } } );
  checkBoundaries( "21_adjacent_wrap.cli", { 1, 5, 6, 12, 42, 47, 76, 80 }, { flow, level }, { { 7, 0 }, { 2 } } );
  checkBoundaries( "22_change_at_closure.cli", { 1, 10, 42, 47, 76, 85 }, { level, flow }, { { 0 }, { 4 } } );
  checkBoundaries( "23_all_mixed.cli", { 1, 40, 41, 42, 47, 76, 85 }, { flow, level }, { { 0 }, { 2, 3, 4, 5 } } );

  checkBoundaries( "24_almost_all.cli", { 1, 3, 42, 47, 76, 85 }, { flow }, { { 1, 2, 3, 4 } } );
  checkBoundaries( "25_reference.cli", { 1, 10, 20, 30, 35, 42, 47, 76 }, { flow, flow, level }, { { 1 }, { 3 }, { 5 } } );
  checkBoundaries( "26_insert_same.cli", { 1, 10, 20, 23, 26, 30, 35, 42, 47, 76 }, { flow, flow, flow, level }, { { 1 }, { 3 }, { 5 }, { 7 } } );
  checkBoundaries( "27_insert_other.cli", { 1, 10, 20, 23, 26, 30, 35, 42, 47, 76 }, { flow, level, flow, level }, { { 1 }, { 3 }, { 5 }, { 7 } } );
  checkBoundaries( "28_change_type.cli", { 1, 10, 20, 30, 35, 42, 47, 76 }, { flow, level, level }, { { 1 }, { 3 }, { 5 } } );
  checkBoundaries( "29_shift.cli", { 1, 12, 22, 29, 34, 42, 44, 47, 49, 76 }, { flow, flow, level }, { { 1 }, { 3 }, { 6, 7 } } );
  checkBoundaries( "30_replace.cli", { 1, 10, 20, 36, 39, 42, 47, 76 }, { flow, flow, level }, { { 1 }, { 3 }, { 5 } } );

  const auto checkIsolatedVertex = [&]( const QString &fileName, int row )
  {
    ReosTelemacBoundaries actual( estimationMesh.get(), testFile( "/telemac/boundaries/" + fileName ) );
    QVERIFY( !actual.isValid() );
    QCOMPARE( actual.isolatedVertexRow(), row );
    QVERIFY( actual.envelop().isEmpty() );
    QVERIFY( actual.boundaryConditionTypes().isEmpty() );
    QVERIFY( actual.liquidDomainSegmentIndex().isEmpty() );
  };
  checkIsolatedVertex( "31_isolated_flow.cli", 10 );
  checkIsolatedVertex( "32_isolated_wall.cli", 21 );
}

void ReosTelemacTesting::telemacBoundariesWithHoles()
{
  ReosCoreModule::Message message;
  std::unique_ptr<ReosMesh> mesh( ReosMesh::createMeshFrameFromFile( testFile( "/telemac/riv_art/geo_t2d_riv_art.slf" ), QString(), message ) );
  ReosTelemacBoundaries boundaries( mesh.get(), testFile( "/telemac/riv_art/geo_t2d_riv_art.cli" ) );

  QCOMPARE( 3484, boundaries.boundaryVertexCount() );
  QCOMPARE( 3, boundaries.holes().count() );

  QCOMPARE( boundaries.boundaryConditionTypes().count(), 2 );
  QCOMPARE( boundaries.boundaryConditionTypes().at( 0 ), ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  QCOMPARE( boundaries.boundaryConditionTypes().at( 1 ), ReosHydraulicStructureBoundaryCondition::Type::InputFlow );
  QCOMPARE( boundaries.liquidDomainSegmentIndex().count(), 2 );
  QCOMPARE( boundaries.liquidDomainSegmentIndex().at( 0 ), QList<int>( { 9 } ) );
  QCOMPARE( boundaries.liquidDomainSegmentIndex().at( 1 ), QList<int>( { 94 } ) );
}

void ReosTelemacTesting::buildStructure()
{
  QPolygonF domain;
  domain << QPointF( 495537.14930738694965839, 1996798.24522213893942535 );
  domain << QPointF( 495541.044451420661062, 1996649.45072005619294941 );
  domain << QPointF( 495816.04162018373608589, 1996651.00877766986377537 );
  domain << QPointF( 495819.15773541055386886, 1996435.21779820742085576 );
  domain << QPointF( 495994.43921691790455952, 1996437.55488462746143341 );
  domain << QPointF( 495988.20698646450182423, 1996813.04676946741528809 );
  ReosHydraulicNetworkContext context = coreModule->hydraulicNetwork()->context();
  ReosHydraulicStructure2D *hydraulicStructure = new ReosHydraulicStructure2D( domain, coreModule->gisEngine()->crsFromEPSG( 32620 ), context );
  QVERIFY( hydraulicStructure );
  coreModule->hydraulicNetwork()->addElement( hydraulicStructure );

  // Boundary condition
  ReosGeometryStructureVertex *vert1 = hydraulicStructure->geometryStructure()->searchForVertex( ReosMapExtent( ReosSpatialPosition( 495537, 1996798 ), ReosSpatialPosition( 495538, 1996799 ) ) );
  QVERIFY( vert1 );

  ReosGeometryStructureVertex *vert2 = hydraulicStructure->geometryStructure()->searchForVertex( ReosMapExtent( ReosSpatialPosition( 495542, 1996649 ), ReosSpatialPosition( 495541, 1996650 ) ) );
  QVERIFY( vert2 );

  ReosGeometryStructureVertex *vert3 = hydraulicStructure->geometryStructure()->searchForVertex( ReosMapExtent( ReosSpatialPosition( 495819, 1996435 ), ReosSpatialPosition( 495820, 1996436 ) ) );
  QVERIFY( vert3 );

  ReosGeometryStructureVertex *vert4 = hydraulicStructure->geometryStructure()->searchForVertex( ReosMapExtent( ReosSpatialPosition( 495994., 1996437 ), ReosSpatialPosition( 495995, 1996438 ) ) );
  QVERIFY( vert4 );

  hydraulicStructure->geometryStructure()->addBoundaryCondition( vert1, vert2, QString( "Upstream" ) );
  hydraulicStructure->geometryStructure()->addBoundaryCondition( vert3, vert4, QString( "Downstream" ) );

  const QList<ReosHydraulicStructureBoundaryCondition *> bcList = hydraulicStructure->boundaryConditions();
  QCOMPARE( bcList.count(), 2 );
  ReosHydraulicStructureBoundaryCondition *upstreamBC = nullptr;
  ReosHydraulicStructureBoundaryCondition *downstreamBC = nullptr;
  for ( ReosHydraulicStructureBoundaryCondition *bc : bcList )
  {
    if ( bc->elementName() == QString( "Upstream" ) )
      upstreamBC = bc;
    if ( bc->elementName() == QString( "Downstream" ) )
      downstreamBC = bc;
  }

  QVERIFY( upstreamBC );
  QVERIFY( downstreamBC );

  upstreamBC->setDefaultConditionType( ReosHydraulicStructureBoundaryCondition::Type::InputFlow );

  std::unique_ptr<ReosHydrograph> usHyd( new ReosHydrograph() );
  usHyd->setValue( QDateTime( QDate( 2022, 01, 01 ), QTime( 0, 0, 0 ), Qt::UTC ), 0 );
  usHyd->setValue( QDateTime( QDate( 2022, 01, 01 ), QTime( 0, 30, 0 ), Qt::UTC ), 100 );
  usHyd->setValue( QDateTime( QDate( 2022, 01, 01 ), QTime( 1, 0, 0 ), Qt::UTC ), 100 );
  upstreamBC->gaugedHydrographsStore()->addHydrograph( usHyd.release() );
  upstreamBC->setGaugedHydrographIndex( 0 );
  upstreamBC->setInternalHydrographOrigin( ReosHydrographJunction::GaugedHydrograph );

  downstreamBC->setDefaultConditionType( ReosHydraulicStructureBoundaryCondition::Type::OutputLevel );
  downstreamBC->constantWaterElevation()->setValue( 2 );

  ReosMeshResolutionController *meshResolControl = hydraulicStructure->meshResolutionController();
  QVERIFY( meshResolControl );
  QCOMPARE( hydraulicStructure->mesh()->vertexCount(), 0 );

  meshResolControl->defaultSize()->setValue( 50 );
  hydraulicStructure->generateMesh();
  QCOMPARE( hydraulicStructure->mesh()->vertexCount(), 86 );

  hydraulicStructure->mesh()->applyConstantZValue( 0, coreModule->gisEngine()->crsFromEPSG( 32620 ) );
  QCOMPARE( hydraulicStructure->mesh()->vertexElevation( 0 ), 0 );

  ReosHydraulicScheme *scheme = coreModule->hydraulicNetwork()->currentScheme();

  // Telemac simulation
  QVERIFY( hydraulicStructure->addSimulation( QStringLiteral( "telemac2D" ) ) );
  ReosTelemac2DSimulation *telemacSim = dynamic_cast<ReosTelemac2DSimulation *>( hydraulicStructure->currentSimulation() );

  QVERIFY( telemacSim );
  telemacSim->setEquation( ReosTelemac::Equation::FiniteVolume );
  telemacSim->setVolumeFiniteEquation( ReosTelemac::VolumeFiniteScheme::HLLC );
  telemacSim->timeStep()->setValue( ReosDuration( 1.0, ReosDuration::minute ) );
  telemacSim->outputPeriodResult2D()->setValue( 5 );
  telemacSim->outputPeriodResultHydrograph()->setValue( 1 );

  telemacSim->setInitialCondition( ReosTelemac2DInitialCondition::Type::ConstantLevelNoVelocity );

  ReosTelemac2DInitialConstantWaterLevel *initialConstantWaterLevel = qobject_cast<ReosTelemac2DInitialConstantWaterLevel *>( telemacSim->initialCondition() );
  QVERIFY( initialConstantWaterLevel );
  initialConstantWaterLevel->initialWaterLevel()->setValue( 2.0 );

  ReosModule::Message message;
  ReosSimulationData simData = hydraulicStructure->simulationData( scheme->id(), message );

  QVERIFY( message.type == ReosModule::Simple );
  QCOMPARE( simData.boundaryVertices.count(), 6 );
  QCOMPARE( simData.waterDepthIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.waterLevelIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.velocityIniLocation, ReosSimulationData::None );

  telemacSim->setInitialCondition( ReosTelemac2DInitialCondition::Type::FromOtherSimulation );

  telemacSim->setInitialCondition( ReosTelemac2DInitialCondition::Type::FromOtherSimulation );
  simData = hydraulicStructure->simulationData( scheme->id(), message );
  QVERIFY( message.type == ReosModule::Error );
  QCOMPARE( simData.waterDepthIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.waterLevelIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.velocityIniLocation, ReosSimulationData::None );

  telemacSim->setInitialCondition( ReosTelemac2DInitialCondition::Type::Interpolation );
  simData = hydraulicStructure->simulationData( scheme->id(), message );
  QVERIFY( message.type == ReosModule::Error );
  QCOMPARE( simData.waterDepthIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.waterLevelIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.velocityIniLocation, ReosSimulationData::None );

  ReosTelemac2DInitialConditionFromInterpolation *interCi = dynamic_cast<ReosTelemac2DInitialConditionFromInterpolation *>( telemacSim->initialCondition() );
  interCi->firstValue()->setValue( 4 );
  interCi->secondValue()->setValue( 3 );
  QPolygonF interLine;
  interLine << QPointF( 495593.83, 1996741.39 );
  interCi->setLine( interLine, coreModule->gisEngine()->crsFromEPSG( 32620 ) );
  simData = hydraulicStructure->simulationData( scheme->id(), message );
  QVERIFY( message.type == ReosModule::Error );
  QCOMPARE( simData.waterDepthIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.waterLevelIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.velocityIniLocation, ReosSimulationData::None );

  interLine << QPointF( 495888.53, 1996727.71 );
  interCi->setLine( interLine, coreModule->gisEngine()->crsFromEPSG( 32620 ) );
  simData = hydraulicStructure->simulationData( scheme->id(), message );
  QVERIFY( message.type == ReosModule::Simple );
  QCOMPARE( simData.waterDepthIniLocation, ReosSimulationData::Vertex );
  QCOMPARE( simData.waterLevelIniLocation, ReosSimulationData::Vertex );
  QCOMPARE( simData.velocityIniLocation, ReosSimulationData::Vertex );
  int vertexCount = 86;
  QCOMPARE( simData.waterLevelIni.count(), vertexCount );
  QCOMPARE( simData.waterDepthIni.count(), vertexCount );
  QCOMPARE( simData.velocityIni.count(), vertexCount * 2 );

  for ( int vi = 0; vi < vertexCount; ++vi )
  {
    QVERIFY( simData.waterLevelIni.at( vi ) <= 4 && simData.waterLevelIni.at( vi ) >= 3 );
    QVERIFY( simData.waterDepthIni.at( vi ) <= 4 && simData.waterDepthIni.at( vi ) >= 3 );
    QVERIFY( simData.velocityIni.at( vi ) == 0 );
  }

  telemacSim->setInitialCondition( ReosTelemac2DInitialCondition::Type::LastTimeStep );
  simData = hydraulicStructure->simulationData( scheme->id(), message );
  QVERIFY( message.type == ReosModule::Error );
  QCOMPARE( simData.waterDepthIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.waterLevelIniLocation, ReosSimulationData::None );
  QCOMPARE( simData.velocityIniLocation, ReosSimulationData::None );

  telemacSim->setInitialCondition( ReosTelemac2DInitialCondition::Type::ConstantLevelNoVelocity );

  coreModule->saveProject( projectDir.filePath( "telemac_model" ) );
  QVERIFY( hydraulicStructure->runSimulation( coreModule->hydraulicNetwork()->currentScheme()->calculationContext() ) );

  QVERIFY( hydraulicStructure->hasResults() );
  ReosHydraulicSimulationResults *result = hydraulicStructure->results( coreModule->hydraulicNetwork()->currentScheme() );
  QVERIFY( result );
  QCOMPARE( result->groupCount(), 3 );
  QCOMPARE( result->datasetCount( 0 ), 13 );

  telemacSim->setInitialCondition( ReosTelemac2DInitialCondition::Type::LastTimeStep );
  simData = hydraulicStructure->simulationData( scheme->id(), message );
  QVERIFY( message.type == ReosModule::Simple );
  QCOMPARE( simData.waterDepthIniLocation, ReosSimulationData::Vertex );
  QCOMPARE( simData.waterLevelIniLocation, ReosSimulationData::Vertex );
  QCOMPARE( simData.velocityIniLocation, ReosSimulationData::Vertex );
  QCOMPARE( simData.waterLevelIni.count(), vertexCount );
  QCOMPARE( simData.waterDepthIni.count(), vertexCount );
  QCOMPARE( simData.velocityIni.count(), vertexCount * 2 );
  for ( int vi = 0; vi < vertexCount; ++vi )
  {
    QVERIFY( simData.waterLevelIni.at( vi ) <= 4 && simData.waterLevelIni.at( vi ) >= 1.95 );
    QVERIFY( simData.waterDepthIni.at( vi ) <= 4 && simData.waterDepthIni.at( vi ) >= 1.95 );
    QVERIFY( simData.velocityIni.at( vi ) != 0 );
  }

  coreModule->saveProject( projectDir.filePath( "telemac_model" ) );
  QVERIFY( hydraulicStructure->runSimulation( coreModule->hydraulicNetwork()->currentScheme()->calculationContext() ) );

  QVERIFY( hydraulicStructure->hasResults() );
  result = hydraulicStructure->results( coreModule->hydraulicNetwork()->currentScheme() );
  QVERIFY( result );
  QCOMPARE( result->groupCount(), 3 );
  QCOMPARE( result->datasetCount( 0 ), 13 );
}

void ReosTelemacTesting::importStructureBridge()
{
  QString originalFilesPath = testFile( "/telemac/bridge" );
  QString workingDirPath = tempFile( "telemac_bridge" );
  QDir workingDir( workingDirPath );

  // copy all files in orginalFilesPath to workingDir after deleting of the content of workingDir
  std::filesystem::remove_all( workingDirPath.toStdString() );
  std::filesystem::create_directories( workingDirPath.toStdString() );
  for ( const auto &entry : std::filesystem::recursive_directory_iterator( originalFilesPath.toStdString() ) )
  {
    std::filesystem::path relativePath = std::filesystem::relative( entry.path(), originalFilesPath.toStdString() );
    std::filesystem::path targetPath = std::filesystem::path( workingDirPath.toStdString() ) / relativePath;
    std::filesystem::create_directories( targetPath.parent_path() );
    if ( !std::filesystem::exists( targetPath ) )
      std::filesystem::copy( entry.path(), targetPath );
  }

  ReosHydraulicNetworkContext context = coreModule->hydraulicNetwork()->context();
  std::unique_ptr<ReosTelemacStructureImporterSource> importerSource( new ReosTelemacStructureImporterSource( workingDir.absoluteFilePath( "t2d_bridge.cas" ), context ) );

  importerSource->setReferenceTime( QDateTime( QDate( 2022, 01, 01 ), QTime( 0, 0, 0 ), QTimeZone::UTC ) );

  std::unique_ptr<ReosStructureImporter> importer( importerSource->createImporter() );
  QVERIFY( importer );

  ReosHydraulicStructure2D *structure = ReosHydraulicStructure2D::create( importer.get(), coreModule->hydraulicNetwork()->context() );
  QList<ReosHydraulicStructureBoundaryCondition *> bcs = structure->boundaryConditions();

  QCOMPARE( 2, bcs.count() );
  if ( bcs.at( 0 )->conditionType() == ReosHydraulicStructureBoundaryCondition::Type::OutputLevel )
    std::swap( bcs[0], bcs[1] );

  ReosHydraulicStructureBoundaryCondition *bc1 = bcs.at( 0 );
  ReosHydraulicStructureBoundaryCondition *bc2 = bcs.at( 1 );

  ReosSpatialPosition pos1 = bc1->spatialPosition();
  QVERIFY( pos1 == ReosSpatialPosition( 0.0, 125.0, "" ) );

  ReosSpatialPosition pos2 = bc2->spatialPosition();
  QVERIFY( pos2 == ReosSpatialPosition( 1000.0, 125.0, "" ) );

  ReosMesh *mesh = structure->mesh();

  QCOMPARE( mesh->vertexCount(), 2626 );
  QVERIFY( !std::isnan( mesh->vertexElevation( 5 ) ) );

  ReosTopographyCollection *topoCollection = structure->topographyCollecion();
  QVERIFY( topoCollection );
  QCOMPARE( topoCollection->topographyCount(), 1 );

  topoCollection->prepare( QString() );
  double z = topoCollection->elevationAt( QPointF( 615.3, 130.1 ) );
  QVERIFY( equal( z, 0.3847, 0.001 ) );

  QVERIFY( structure->currentSimulation() );
  if ( false && !structure->currentSimulation()->hasResult( context.currentSchemeId() ) )
  {
    coreModule->saveProject( workingDir.filePath( "telemac_imported_model" ) );
    ReosCalculationContext calculationContext = coreModule->hydraulicNetwork()->currentScheme()->calculationContext();
    calculationContext.setTimeWindow( ReosTimeWindow( QDateTime( QDate( 2022, 01, 01 ), QTime( 0, 0, 0 ), QTimeZone::UTC ), QDateTime( QDate( 2022, 01, 01 ), QTime( 1, 0, 0 ), QTimeZone::UTC ) ) );

    structure->runSimulation( calculationContext );
  }

  coreModule->saveProject( workingDir.filePath( "telemac_imported_model" ) );
  coreModule->clearProject();
  coreModule->openProject( workingDir.filePath( "telemac_imported_model.lkn" ) );

  QList<ReosHydraulicNetworkElement *> structureElements = coreModule->hydraulicNetwork()->hydraulicNetworkElements( ReosHydraulicStructure2D::staticType() );
  QVERIFY( structureElements.count() > 0 );

  structure = dynamic_cast<ReosHydraulicStructure2D *>( structureElements.at( 0 ) );
  bcs = structure->boundaryConditions();
  QCOMPARE( 2, bcs.count() );
  bc1 = bcs.at( 0 );
  bc2 = bcs.at( 1 );

  pos1 = bc1->spatialPosition();
  QVERIFY( pos1 == ReosSpatialPosition( 0.0, 125.0, "" ) || pos1 == ReosSpatialPosition( 1000.0, 125.0, "" ) );

  pos2 = bc2->spatialPosition();
  QVERIFY( pos2 == ReosSpatialPosition( 1000.0, 125.0, "" ) || pos2 == ReosSpatialPosition( 0.0, 125.0, "" ) );
}

void ReosTelemacTesting::importStructureWithHoles()
{
  QString originalFilesPath = testFile( "/telemac/riv_art" );
  QString workingDirPath = tempFile( "telemac_riv_art" );
  QDir workingDir( workingDirPath );

  // copy all files in orginalFilesPath to workingDir after deleting of the content of workingDir
  std::filesystem::remove_all( workingDirPath.toStdString() );
  std::filesystem::create_directories( workingDirPath.toStdString() );
  // we need to copy all the files to  workingDirPath preserving the relative path, because the .cas file contains relative paths to the other files
  for ( const auto &entry : std::filesystem::recursive_directory_iterator( originalFilesPath.toStdString() ) )
  {
    std::filesystem::path relativePath = std::filesystem::relative( entry.path(), originalFilesPath.toStdString() );
    std::filesystem::path targetPath = std::filesystem::path( workingDirPath.toStdString() ) / relativePath;
    std::filesystem::create_directories( targetPath.parent_path() );
    if ( !std::filesystem::exists( targetPath ) )
      std::filesystem::copy( entry.path(), targetPath );
  }

  ReosHydraulicNetworkContext context = coreModule->hydraulicNetwork()->context();
  std::unique_ptr<ReosTelemacStructureImporterSource> importerSource( new ReosTelemacStructureImporterSource( workingDir.absoluteFilePath( "t2d_riv_art.cas" ), context ) );
  importerSource->setReferenceTime( QDateTime( QDate( 2022, 01, 01 ), QTime( 0, 0, 0 ), QTimeZone::UTC ) );

  std::unique_ptr<ReosStructureImporter> importer( importerSource->createImporter() );
  QVERIFY( importer );

  ReosHydraulicStructure2D *structure = ReosHydraulicStructure2D::create( importer.get(), coreModule->hydraulicNetwork()->context() );

  QList<ReosHolePoint> holePoints = structure->geometryStructure()->holePoints( QString() );
  QCOMPARE( holePoints.count(), 3 );

  QList<ReosHydraulicStructureBoundaryCondition *> bcs = structure->boundaryConditions();

  QCOMPARE( 2, bcs.count() );
  if ( bcs.at( 0 )->conditionType() == ReosHydraulicStructureBoundaryCondition::Type::OutputLevel )
    std::swap( bcs[0], bcs[1] );

  ReosHydraulicStructureBoundaryCondition *bc1 = bcs.at( 0 );
  ReosHydraulicStructureBoundaryCondition *bc2 = bcs.at( 1 );

  ReosSpatialPosition pos1 = bc1->spatialPosition();
  ReosSpatialPosition pos2 = bc2->spatialPosition();
  QVERIFY( pos1 == ReosSpatialPosition( -20.0, 0.4949999898672104, "" ) || pos1 == ReosSpatialPosition( -22.0, 0.4949999898672104, "" ) );
  QVERIFY( pos2 == ReosSpatialPosition( -22.0, 0.4949999898672104, "" ) || pos2 == ReosSpatialPosition( -20.0, 0.4949999898672104, "" ) );


  QVERIFY( structure->currentSimulation() );
  if ( false && !structure->currentSimulation()->hasResult( context.currentSchemeId() ) )
  {
    coreModule->saveProject( workingDir.filePath( "telemac_imported_model" ) );
    ReosCalculationContext calculationContext = coreModule->hydraulicNetwork()->currentScheme()->calculationContext();
    calculationContext.setTimeWindow( ReosTimeWindow( QDateTime( QDate( 2022, 01, 01 ), QTime( 0, 0, 0 ), QTimeZone::UTC ), QDateTime( QDate( 2022, 01, 01 ), QTime( 1, 0, 0 ), QTimeZone::UTC ) ) );

    structure->runSimulation( calculationContext );
  }

  coreModule->saveProject( workingDir.filePath( "telemac_imported_model" ) );
}

QTEST_MAIN( ReosTelemacTesting )
#include "test_telemac.moc"
