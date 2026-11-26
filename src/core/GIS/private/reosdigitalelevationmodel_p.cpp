/***************************************************************************
                      reosdigitalelevationmodel.cpp
                     --------------------------------------
Date                 : 01-10-2020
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

#include <QMutexLocker>

#include "reosprocess.h"
#include "reosdigitalelevationmodel_p.h"
#include "reosrasterline.h"

#include <qgsrasteridentifyresult.h>
#include <qgslinestring.h>
#include <qgszonalstatistics.h>
#include <qgscoordinatetransform.h>
#include <qgsdistancearea.h>
#include <qgsgeometry.h>
#include <qgsmeshlayerutils.h>
#include <qgsproviderregistry.h>
#include <qgsunittypes.h>
#include <qgstriangularmesh.h>

ReosDigitalElevationModelRaster_p::ReosDigitalElevationModelRaster_p( QgsRasterLayer *rasterLayer, const QgsCoordinateTransformContext &transformContext )
  : ReosDigitalElevationModel_p( transformContext )
{
  if ( rasterLayer )
  {
    mDataProvider.reset( rasterLayer->dataProvider()->clone() );
    mCrs = rasterLayer->crs();
    mSourceId = rasterLayer->id();
    QgsRectangle qgsRasterExtent = mDataProvider->extent();
    mExtent = ReosRasterExtent( ReosMapExtent( qgsRasterExtent.toRectF() ), mDataProvider->xSize(), mDataProvider->ySize() );
    mExtent.setCrs( mCrs.toWkt() );
  }
}

ReosDigitalElevationModelRaster_p::ReosDigitalElevationModelRaster_p( const QString &uri, const QgsCoordinateTransformContext &transformContext )
  : ReosDigitalElevationModel_p( transformContext )
{
  mDataProvider.reset( qobject_cast<QgsRasterDataProvider *>( QgsProviderRegistry::instance()->createProvider( "gdal", uri ) ) );
  if ( mDataProvider )
  {
    mCrs = mDataProvider->crs();
    QgsRectangle qgsRasterExtent = mDataProvider->extent();
    mExtent = ReosRasterExtent( ReosMapExtent( qgsRasterExtent.toRectF() ), mDataProvider->xSize(), mDataProvider->ySize() );
    mExtent.setCrs( mCrs.toWkt() );
  }
}

double ReosDigitalElevationModelRaster_p::elevationAt( const QgsPointXY &point, const QgsCoordinateTransform &transformToDem ) const
{
  QgsPointXY pointInDem;
  if ( transformToDem.isValid() )
  {
    try
    {
      pointInDem = transformToDem.transform( point );
    }
    catch ( QgsCsException & )
    {
      pointInDem = point;
    }
  }
  else
  {
    pointInDem = point;
  }


  bool ok = false;
  double result = mDataProvider->sample( pointInDem, 1, &ok );
  if ( ok )
    return result == mDataProvider->sourceNoDataValue( 1 ) ? std::numeric_limits<double>::quiet_NaN() : result;
  else
    return std::numeric_limits<double>::quiet_NaN();
}

double ReosDigitalElevationModelRaster_p::elevationAt( const QPointF &point, const QString &pointCrs ) const
{
  assert( mDataProvider );

  QgsCoordinateReferenceSystem ptCrs = QgsCoordinateReferenceSystem::fromWkt( pointCrs );
  return elevationAt( QgsPointXY( point ), transformToDem( ptCrs ) );
}

QgsCoordinateReferenceSystem ReosDigitalElevationModelRaster_p::qgsCrs() const
{
  return mCrs;
}

QPolygonF ReosDigitalElevationModelRaster_p::elevationOnPolyline( const QPolygonF &polyline, const QString &polylineCrs, ReosProcess *process ) const
{
  assert( mDataProvider );

  QPolygonF ret;

  if ( polyline.isEmpty() )
    return ret;

  ret.append( QPointF( 0, elevationAt( polyline.first(), polylineCrs ) ) );

  QgsCoordinateReferenceSystem qgsCrs = QgsCoordinateReferenceSystem::fromWkt( polylineCrs );
  QgsDistanceArea distanceCalculation;
  distanceCalculation.setSourceCrs( qgsCrs, transformContext() );
  if ( qgsCrs.isValid() )
    distanceCalculation.setEllipsoid( "EPSG:7030" );
  Qgis::DistanceUnit unit = distanceCalculation.lengthUnits();
  double unitFactor = QgsUnitTypes::fromUnitToUnitFactor( unit, Qgis::DistanceUnit::Meters );

  double s = 0;
  for ( int i = 0; i < polyline.count() - 1; ++i )
  {
    const QPointF &point1 = polyline.at( i );
    const QPointF &point2 = polyline.at( i + 1 );

    ReosMapExtent segmentExtent;
    segmentExtent.addPointToExtent( point1 );
    segmentExtent.addPointToExtent( point2 );

    ReosRasterExtent rasterExtent;
    if ( process )
      process->setInformation( QObject::tr( "Read DEM for segment %1/%2" ).arg( i + 1 ).arg( polyline.count() - 1 ) );
    float maxValue = 0;
    ReosRasterMemory<float> segmentDEM = extractMemoryRasterSimplePrecision( segmentExtent, rasterExtent, maxValue, polylineCrs, process );

    if ( process && !process->isSuccessful() )
      return ret;

    ReosRasterCellPos pos1 = rasterExtent.mapToCellPos( point1 );
    ReosRasterCellPos pos2 = rasterExtent.mapToCellPos( point2 );

    ReosRasterLine rasterLine( false );
    rasterLine.addPoint( pos1 );
    rasterLine.addPoint( pos2 );
    if ( process )
    {
      process->setMaxProgression( rasterLine.cellCount() );
      process->setInformation( QObject::tr( "Project segment %1/%2" ).arg( i ).arg( polyline.count() ) );
    }


    QVector<QgsPointXY> line;
    line << point1;
    line << point2;

    double len1 = unitFactor * distanceCalculation.measureLine( line );

    for ( unsigned cell = 1; cell < rasterLine.cellCount() - 1; ++cell )
    {
      if ( process )
        process->setCurrentProgression( cell );

      const ReosRasterCellPos &cellPos = rasterLine.cellPosition( cell );
      QPointF pointOnRaster = rasterExtent.cellCenterToMap( cellPos );
      float value = segmentDEM.value( cellPos.row(), cellPos.column() );

      QgsPointXY ptOnRaster( pointOnRaster );
      QgsPointXY projectedPt;
      // project point on pt1-pt2
      ptOnRaster.sqrDistToSegment( point1.x(), point1.y(), point2.x(), point2.y(), projectedPt );
      QVector<QgsPointXY> linePart;
      linePart << point1;
      linePart << projectedPt;
      double lenProj = unitFactor * distanceCalculation.measureLine( linePart );


      ret.append( QPointF( s + lenProj, value ) );

      if ( process && process->isStop() )
        break;
    }

    s = s + len1;
    ret.append( QPointF( s, elevationAt( point2, polylineCrs ) ) );

    if ( process && process->isStop() )
      break;
  }

  if ( process )
    process->setSuccesful( process->isSuccessful() && !process->isStop() );

  return ret;
}

double ReosDigitalElevationModelRaster_p::averageElevationInPolygon( const QPolygonF &polygon, const QString &polygonCrs, ReosProcess *process ) const
{
  assert( mDataProvider );

  QgsCoordinateReferenceSystem qgsCrs = QgsCoordinateReferenceSystem::fromWkt( polygonCrs );
  QgsCoordinateTransform transform( mCrs, qgsCrs, transformContext() );

  ReosMapExtent polygonExtent = ReosMapExtent( polygon );
  polygonExtent.setCrs( polygonCrs );
  if ( process )
    process->setInformation( QObject::tr( "Extract DEM from layer" ) );

  QPolygonF closedPolygon = polygon;
  if ( !closedPolygon.isClosed() )
    closedPolygon.append( closedPolygon.first() );

  QgsGeometry geometry = QgsGeometry::fromQPolygonF( closedPolygon );

  if ( transform.isValid() )
  {
    try
    {
      geometry.transform( transform );
    }
    catch ( QgsCsException & )
    {
      geometry = QgsGeometry::fromQPolygonF( polygon );
    }
  }


  QMap<Qgis::ZonalStatistic, QVariant> result
    = QgsZonalStatistics::calculateStatistics( mDataProvider.get(), geometry, fabs( mExtent.xCellSize() ), fabs( mExtent.yCellSize() ), 1, Qgis::ZonalStatistic::Mean );

  return result.value( Qgis::ZonalStatistic::Mean ).toDouble();
}


#define MULTI_THREAD false

#if MULTI_THREAD
struct AverageElevationJob
{
    int *count;
    double *sum;
    int rowStart;
    int rowEnd;
    bool noDataValueExist;
    double noDataValue;
    const ReosRasterMemory<unsigned char> *grid;
    ReosRasterMemory<float> *demGrid;
};

static void calculateAverageElevation( const AverageElevationJob &job )
{
  for ( int row = job.rowStart; row <= job.rowEnd; ++row )
  {
    for ( int col = 0; col < job.grid->columnCount(); ++col )
    {
      if ( job.grid->value( row, col ) != 0 )
      {
        double value = job.demGrid->value( row, col );
        if ( job.noDataValueExist && value != job.noDataValue )
        {
          *( job.sum ) += value;
          *( job.count ) += 1;
        }
      }
    }
  }
}
#endif


double ReosDigitalElevationModelRaster_p::averageElevationOnGrid( const ReosRasterMemory<unsigned char> &grid, const ReosRasterExtent &gridExtent, ReosProcess *process ) const
{
  double sum = 0;
  size_t valueCount = 0;

  QgsCoordinateReferenceSystem ptCrs = QgsCoordinateReferenceSystem::fromWkt( gridExtent.crs() );
  QgsCoordinateTransform transform( ptCrs, mCrs, transformContext() );
  bool noDataValueExist = mDataProvider->sourceHasNoDataValue( 1 );
  double noDataValue = std::numeric_limits<double>::quiet_NaN();
  if ( noDataValueExist )
    noDataValue = mDataProvider->sourceNoDataValue( 1 );

  if ( process )
  {
    process->setInformation( QObject::tr( "Calculate average elevation from grid" ) );
    process->setMaxProgression( grid.rowCount() );
    process->setCurrentProgression( 0 );
  }
  ReosRasterMemory<float> demGrid = extractMemoryRasterSimplePrecision( gridExtent );
  int totalRowsCount = grid.rowCount();

#if MULTI_THREAD
  int rowPerJob;
  int numThread = ReosProcess::maximumThreads();

  if ( static_cast<int>( numThread ) > totalRowsCount )
    numThread = totalRowsCount;

  QVector<AverageElevationJob> jobs;
  QVector<int> counts( numThread );
  QVector<double> sums( numThread );

  if ( totalRowsCount % numThread == 0 )
    rowPerJob = totalRowsCount / numThread;
  else
  {
    rowPerJob = totalRowsCount / numThread + 1;
  }

  std::vector<std::thread> threads;

  for ( int t = 0; t < static_cast<int>( numThread ); ++t )
  {
    int start = t * rowPerJob;
    int end = std::min( ( t + 1 ) * rowPerJob - 1, totalRowsCount - 1 );

    if ( end >= start )
    {
      AverageElevationJob job( { &( counts[t] ), &( sums[t] ), start, end, noDataValueExist, noDataValue, &grid, &demGrid } );
      threads.emplace_back( calculateAverageElevation, job );
    }
  }

  for ( auto &&t : threads )
  {
    t.join();
  }

  threads.clear();

  for ( int t = 0; t < 1; ++t )
  {
    int start = t * rowPerJob;
    int end = std::min( ( t + 1 ) * rowPerJob - 1, totalRowsCount - 1 );

    if ( end >= start )
    {
      //jobs.append( { & ( counts[t] ), &( sums[t] ), start, end, noDataValueExist, noDataValue, &grid, &demGrid} );
      AverageElevationJob job( { &( counts[t] ), &( sums[t] ), 0, totalRowsCount - 1, noDataValueExist, noDataValue, &grid, &demGrid } );
      threads.emplace_back( calculateAverageElevation, job );
    }
  }

  for ( auto &&t : threads )
  {
    t.join();
  }

  for ( const AverageElevationJob &job : jobs )
  {
    sum += *job.sum;
    valueCount += *job.count;
  }
#else
  for ( int row = 0; row < totalRowsCount; ++row )
  {
    for ( int col = 0; col < grid.columnCount(); ++col )
    {
      if ( grid.value( row, col ) != 0 )
      {
        double value = demGrid.value( row, col );
        if ( !noDataValueExist || value != noDataValue )
        {
          sum += value;
          valueCount += 1;
        }
      }
    }
    if ( process )
    {
      if ( process->isStop() )
        return std::numeric_limits<double>::quiet_NaN();
      process->setCurrentProgression( row );
    }
  }
#endif

  if ( valueCount != 0 )
    return sum / valueCount;
  else
    return std::numeric_limits<double>::quiet_NaN();
}

QList<QList<float> > ReosDigitalElevationModelRaster_p::classifyElevationOnGrid( const ReosRasterMemory<unsigned char> &grid, const ReosRasterExtent &gridExtent, ReosProcess *process ) const
{
  QgsCoordinateReferenceSystem ptCrs = QgsCoordinateReferenceSystem::fromWkt( gridExtent.crs() );
  QgsCoordinateTransform transform( ptCrs, mCrs, transformContext() );
  bool noDataValueExist = mDataProvider->sourceHasNoDataValue( 1 );
  double noDataValue = std::numeric_limits<double>::quiet_NaN();
  if ( noDataValueExist )
    noDataValue = mDataProvider->sourceNoDataValue( 1 );

  if ( process )
  {
    process->setInformation( QObject::tr( "Calculate average elevation from grid" ) );
    process->setMaxProgression( grid.rowCount() );
    process->setCurrentProgression( 0 );
  }
  ReosRasterMemory<float> demGrid = extractMemoryRasterSimplePrecision( gridExtent );
  int totalRowsCount = grid.rowCount();

  QList<QList<float> > ret( 256 );


  QVector<float> demValues = demGrid.values();
  QVector<unsigned char> gridValues = grid.values();

  Q_ASSERT( demValues.count() == gridValues.count() );

  for ( qsizetype i = 0; i < demValues.count(); ++i )
  {
    ret[gridValues[i]].append( demValues[i] );
  }

  return ret;
}

ReosRasterMemory<float> ReosDigitalElevationModelRaster_p::extractMemoryRasterSimplePrecision(
  const ReosMapExtent &destinationExtent, ReosRasterExtent &outputRasterExtent, float &maxValue, const QString &destinationCrs, ReosProcess *process
) const
{
  QgsCoordinateReferenceSystem destCrs = QgsCoordinateReferenceSystem::fromWkt( destinationCrs.isEmpty() ? destinationExtent.crs() : destinationCrs );
  QgsCoordinateTransform transform( mCrs, destCrs, transformContext() );

  QgsRectangle destExtent( destinationExtent.xMapMin(), destinationExtent.yMapMin(), destinationExtent.xMapMax(), destinationExtent.yMapMax() );

  QgsRectangle extentInDEMCoordinates;
  if ( transform.isValid() )
  {
    try
    {
      extentInDEMCoordinates = transform.transformBoundingBox( destExtent, Qgis::TransformDirection::Reverse );
    }
    catch ( QgsCsException & )
    {
      extentInDEMCoordinates = destExtent;
    }
  }
  else
    extentInDEMCoordinates = destExtent;

  outputRasterExtent = rasterExtent( extentInDEMCoordinates );
  outputRasterExtent.setCrs( mCrs.toWkt( Qgis::CrsWktVariant::PreferredGdal ) );

  int xPixCount = outputRasterExtent.xCellCount();
  int yPixCount = outputRasterExtent.yCellCount();

  QgsRectangle adjustedExtent( outputRasterExtent.xMapMin(), outputRasterExtent.yMapMin(), outputRasterExtent.xMapMax(), outputRasterExtent.yMapMax() );

  ReosRasterMemory<float> ret = ReosRasterMemory<float>( yPixCount, xPixCount ); //(row, col)

  std::unique_ptr<QgsRasterBlock> block;
  block.reset( mDataProvider->block( 1, adjustedExtent, xPixCount, yPixCount ) );

  if ( mDataProvider->sourceHasNoDataValue( 1 ) )
    ret.setNodata( mDataProvider->sourceNoDataValue( 1 ) );

  if ( !block->isValid() )
  {
    if ( process )
      process->setSuccesful( false );

    return ret;
  }

  ret.reserveMemory();

  if ( process )
  {
    process->setCurrentProgression( 0 );
    process->setMaxProgression( yPixCount );
  }

  maxValue = 0;
  for ( int i = 0; i < yPixCount; ++i )
  {
    for ( int j = 0; j < xPixCount; ++j )
    {
      float value = float( block->value( i, j ) );
      if ( value != ret.noData() && std::fabs( value ) > maxValue )
        maxValue = std::fabs( value );

      ret.setValue( i, j, value );
      if ( process && process->isStop() )
      {
        ret.freeMemory();
        process->setSuccesful( false );
        return ret;
      }
    }

    if ( process )
      process->setCurrentProgression( i );
  }

  if ( process )
    process->setSuccesful( true );

  return ret;
}

ReosRasterMemory<float> ReosDigitalElevationModelRaster_p::extractMemoryRasterSimplePrecision( const ReosRasterExtent &destinationRasterExtent, ReosProcess *process ) const
{
  QgsCoordinateReferenceSystem destCrs = QgsCoordinateReferenceSystem::fromWkt( destinationRasterExtent.crs() );
  QgsCoordinateTransform transform( mCrs, destCrs, transformContext() );

  QgsRectangle destExtent( destinationRasterExtent.xMapMin(), destinationRasterExtent.yMapMin(), destinationRasterExtent.xMapMax(), destinationRasterExtent.yMapMax() );

  QgsRectangle extentInDEMCoordinates;
  if ( transform.isValid() )
  {
    try
    {
      extentInDEMCoordinates = transform.transform( destExtent, Qgis::TransformDirection::Reverse );
    }
    catch ( QgsCsException & )
    {
      extentInDEMCoordinates = destExtent;
    }
  }
  else
    extentInDEMCoordinates = destExtent;

  double xPixCount = destinationRasterExtent.xCellCount();
  double yPixCount = destinationRasterExtent.yCellCount();

  ReosRasterMemory<float> ret = ReosRasterMemory<float>( yPixCount, xPixCount ); //(row, col)
  std::unique_ptr<QgsRasterBlock> block;
  block.reset( mDataProvider->block( 1, extentInDEMCoordinates, xPixCount, yPixCount ) );

  if ( !block->isValid() )
  {
    if ( process )
      process->setSuccesful( false );

    return ret;
  }

  ret.reserveMemory();

  if ( process )
  {
    process->setCurrentProgression( 0 );
    process->setMaxProgression( yPixCount );
  }

  for ( int i = 0; i < yPixCount; ++i )
  {
    for ( int j = 0; j < xPixCount; ++j )
    {
      ret.setValue( i, j, float( block->value( i, j ) ) );
      if ( process && process->isStop() )
      {
        ret.freeMemory();
        process->setSuccesful( false );
        return ret;
      }
    }

    if ( process )
      process->setCurrentProgression( i );
  }

  if ( process )
    process->setSuccesful( true );

  return ret;
}

QString ReosDigitalElevationModelRaster_p::source() const
{
  return mSourceId;
}

double ReosDigitalElevationModelRaster_p::noDataValue() const
{
  return mDataProvider->sourceNoDataValue( 1 );
}

QString ReosDigitalElevationModelRaster_p::crs() const
{
  return mCrs.toWkt( Qgis::CrsWktVariant::PreferredGdal );
}

ReosRasterExtent ReosDigitalElevationModelRaster_p::rasterExtent( const QgsRectangle &originalExtent ) const
{
  assert( mDataProvider );

  QgsRectangle sourceRasterExtent = mDataProvider->extent();

  double xmin;
  double ymin;
  double xmax;
  double ymax;

  double xPixelSize;
  double yPixelSize;

  if ( mDataProvider->capabilities() & Qgis::RasterInterfaceCapability::Size )
  {
    int xCount = mDataProvider->xSize();
    int yCount = mDataProvider->ySize();

    xPixelSize = sourceRasterExtent.width() / xCount;
    ;
    yPixelSize = sourceRasterExtent.height() / yCount;
  }
  else
  {
    xPixelSize = yPixelSize = std::max( sourceRasterExtent.width(), sourceRasterExtent.height() ) / 10000;
  }


  if ( originalExtent.xMinimum() < sourceRasterExtent.xMinimum() )
    xmin = sourceRasterExtent.xMinimum();
  else
    xmin = int( ( originalExtent.xMinimum() - sourceRasterExtent.xMinimum() ) / xPixelSize ) * xPixelSize + sourceRasterExtent.xMinimum();

  if ( originalExtent.yMinimum() < sourceRasterExtent.yMinimum() )
    ymin = sourceRasterExtent.yMinimum();
  else
    ymin = int( ( originalExtent.yMinimum() - sourceRasterExtent.yMinimum() ) / yPixelSize ) * yPixelSize + sourceRasterExtent.yMinimum();

  if ( originalExtent.xMaximum() > sourceRasterExtent.xMaximum() )
    xmax = sourceRasterExtent.xMaximum();
  else
    xmax = sourceRasterExtent.xMaximum() - int( ( sourceRasterExtent.xMaximum() - originalExtent.xMaximum() ) / xPixelSize ) * xPixelSize;

  if ( originalExtent.yMaximum() > sourceRasterExtent.yMaximum() )
    ymax = sourceRasterExtent.yMaximum();
  else
    ymax = sourceRasterExtent.yMaximum() - int( ( sourceRasterExtent.yMaximum() - originalExtent.yMaximum() ) / yPixelSize ) * yPixelSize;

  int xCount = int( ( xmax - xmin ) / xPixelSize + 0.5 );
  int yCount = int( ( ymax - ymin ) / yPixelSize + 0.5 );

  return ReosRasterExtent( ReosMapExtent( xmin, ymin, xmax, ymax ), xCount, yCount );
}

ReosDigitalElevationModelMesh_p::ReosDigitalElevationModelMesh_p( QgsMeshLayer *meshLayer, const QString &groupZvalue, const QgsCoordinateTransformContext &transformContext )
  : ReosDigitalElevationModel_p( transformContext )
{
  mDataProvider.reset( dynamic_cast<QgsMeshDataProvider *>( QgsProviderRegistry::instance()->createProvider( u"mdal"_s, meshLayer->dataProvider()->dataSourceUri() ) ) );

  int groupCount = mDataProvider->datasetGroupCount();
  for ( int i = 0; i < groupCount; ++i )
  {
    QgsMeshDatasetGroupMetadata meta = mDataProvider->datasetGroupMetadata( i );
    if ( meta.name() == groupZvalue )
    {
      mDatasetIndex = QgsMeshDatasetIndex( i, 0 );
      break;
    }
  }

  QgsMesh mesh;
  mDataProvider->populateMesh( &mesh );
  mTriangularMesh.update( &mesh );
}

QgsCoordinateReferenceSystem ReosDigitalElevationModelMesh_p::qgsCrs() const
{
  return mDataProvider->crs();
}

double ReosDigitalElevationModelMesh_p::elevationAt( const QgsPointXY &point, const QgsCoordinateTransform &transformToDem ) const
{
  QgsPointXY pointInDem;
  if ( transformToDem.isValid() )
  {
    try
    {
      pointInDem = transformToDem.transform( point );
    }
    catch ( QgsCsException & )
    {
      pointInDem = point;
    }
  }
  else
  {
    pointInDem = point;
  }

  const int faceIndex = mTriangularMesh.faceIndexForPoint_v2( transformToDem.transform( pointInDem ) );
  const QgsMeshFace &face = mTriangularMesh.triangles()[faceIndex];
  const int v1 = face[0], v2 = face[1], v3 = face[2];
  const QgsPoint p1 = mTriangularMesh.vertices()[v1], p2 = mTriangularMesh.vertices()[v2], p3 = mTriangularMesh.vertices()[v3];
  const QgsMeshDatasetValue val1 = mDataProvider->datasetValue( mDatasetIndex, v1 );
  const QgsMeshDatasetValue val2 = mDataProvider->datasetValue( mDatasetIndex, v2 );
  const QgsMeshDatasetValue val3 = mDataProvider->datasetValue( mDatasetIndex, v3 );
  return QgsMeshLayerUtils::interpolateFromVerticesData( p1, p2, p3, val1.x(), val2.x(), val3.x(), pointInDem );
}

double ReosDigitalElevationModelMesh_p::elevationAt( const QPointF &point, const QString &pointCrs ) const
{
  assert( mDataProvider );

  QgsCoordinateReferenceSystem ptCrs = QgsCoordinateReferenceSystem::fromWkt( pointCrs );
  return elevationAt( QgsPointXY( point ), transformToDem( ptCrs ) );
}

ReosDigitalElevationModel_p::ReosDigitalElevationModel_p( const QgsCoordinateTransformContext &transformContext )
  : mTransformContext( transformContext )
{
}

ReosDigitalElevationModel_p::~ReosDigitalElevationModel_p() = default;


QgsCoordinateTransformContext ReosDigitalElevationModel_p::transformContext() const
{
  return mTransformContext;
}

QgsCoordinateTransform ReosDigitalElevationModel_p::transformToDem( const QgsCoordinateReferenceSystem &sourceCrs ) const
{
  return QgsCoordinateTransform( sourceCrs, qgsCrs(), mTransformContext );
}
