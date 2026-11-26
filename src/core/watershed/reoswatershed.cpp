/***************************************************************************
                      reoswatershed.cpp
                     --------------------------------------
Date                 : 10-2020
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

#include "reoswatershed.h"
#include "reosgisengine.h"
#include "reosrunoffmodel.h"
#include "reostransferfunction.h"
#include "reosdigitalelevationmodel.h"
#include "reossyntheticrainfall.h"
#include "reoshydrograph.h"
#include "reoswatershedtree.h"
#include "reosmapextent.h"


#include <QMessageBox>
#include <QElapsedTimer>
#include <QFile>
#include <QTextStream>


ReosWatershed::ReosWatershed()
{
  init();
}

ReosWatershed::ReosWatershed( const QPolygonF &delineating, const ReosSpatialPosition &outletPoint, const QString &wktCrs )
  : ReosWatershed( delineating, outletPoint, ReosWatershed::Manual )
{
  mWktCrs = wktCrs;
}

ReosWatershed::ReosWatershed( const QPolygonF &delineating, const ReosSpatialPosition &outletPoint, ReosWatershed::Type type )
  : mType( type )
  , mExtent( delineating )
  , mDelineating( delineating )
  , mOutletPoint( outletPoint )
{
  init();
}

ReosWatershed::ReosWatershed(
  const QPolygonF &delineating,
  const ReosSpatialPosition &outletPoint,
  ReosWatershed::Type type,
  const QPolygonF &downstreamLine,
  const QPolygonF &streamPath,
  const ReosRasterWatershed::Watershed &rasterizedWatershed,
  const ReosRasterExtent &rasterizedWatershedExtent,
  const QString &refLayerId,
  const QString &crs
)
  : mType( type )
  , mExtent( delineating )
  , mDelineating( delineating )
  , mDelineatingReferenceLayer( refLayerId )
  , mOutletPoint( outletPoint )
  , mDownstreamLine( downstreamLine )
  , mStreamPath( streamPath )
  , mStreamPathCrs( crs )
  , mWktCrs( crs )
{
  init();
  RasterizedWatershedData rw { rasterizedWatershed, rasterizedWatershedExtent };
  mRasterizedWatershedData.insert( { refLayerId, rw } );
}

ReosWatershed::ReosWatershed(
  const QPolygonF &delineating,
  const ReosSpatialPosition &outletPoint,
  ReosWatershed::Type type,
  const QPolygonF &downstreamLine,
  const QPolygonF &streamPath,
  const ReosRasterWatershed::Directions &direction,
  const ReosRasterWatershed::Watershed &rasterizedWatershed,
  const ReosRasterExtent &rasterExtent,
  const QString &refLayerId,
  const QString &crs
)
  : mType( type )
  , mExtent( delineating )
  , mDelineating( delineating )
  , mDelineatingReferenceLayer( refLayerId )
  , mOutletPoint( outletPoint )
  , mDownstreamLine( downstreamLine )
  , mStreamPath( streamPath )
  , mStreamPathCrs( crs )
  , mWktCrs( crs )
{
  init();
  DirectionData dir { direction, rasterExtent };
  mDirectionData.insert( { refLayerId, dir } );

  RasterizedWatershedData rw { rasterizedWatershed, rasterExtent };
  mRasterizedWatershedData.insert( { refLayerId, rw } );
}

void ReosWatershed::attachToTree( ReosWatershedTree *tree )
{
  mTree = tree;
  mDelineating = QPolygonF();
}

ReosParameterString *ReosWatershed::watershedName() const
{
  return mName;
}

void ReosWatershed::setWatershedName( const QString &name )
{
  mName->setValue( name );
  emit dataChanged();
}

ReosMapExtent ReosWatershed::extent() const
{
  if ( mTree )
    return mTree->polygonWatershed()->watershedExtent( id(), mTree->crs() );

  return mExtent;
}

bool ReosWatershed::contain( const ReosSpatialPosition &point ) const
{
  if ( !extent().contains( point ) )
    return false;

  return ReosGeometryUtils::pointIsInsidePolygon( point.position(), delineating( point.crs() ) );
}

ReosInclusionType ReosWatershed::contain( const QPolygonF &line, const QString &lineCrs ) const
{
  return ReosGeometryUtils::polylineIsInsidePolygon( line, delineating( lineCrs ) );
}

bool ReosWatershed::hasDirectiondata( const QString &layerId ) const
{
  bool localDirectionPresent = mDirectionData.find( layerId ) != mDirectionData.end();
  return localDirectionPresent || ( mDownstreamWatershed && mDownstreamWatershed->hasDirectiondata( layerId ) );
}

ReosRasterWatershed::Directions ReosWatershed::directions( const QString &layerId ) const
{
  std::map<QString, DirectionData>::const_iterator it = mDirectionData.find( layerId );

  if ( it != mDirectionData.end() )
    return it->second.directionRaster.uncompressRaster();

  if ( mDownstreamWatershed )
    return mDownstreamWatershed->directions( layerId );

  return ReosRasterWatershed::Directions();
}

ReosRasterExtent ReosWatershed::directionExtent( const QString &layerId ) const
{
  std::map<QString, DirectionData>::const_iterator it = mDirectionData.find( layerId );

  if ( it != mDirectionData.end() )
    return it->second.directionExtent;

  if ( mDownstreamWatershed )
    return mDownstreamWatershed->directionExtent( layerId );

  return ReosRasterExtent();
}

QPolygonF ReosWatershed::delineating( const QString &destinationCrs ) const
{
  if ( mTree )
    return mTree->polygonWatershed()->watershedDelineating( id(), destinationCrs.isEmpty() ? mTree->crs() : destinationCrs );

  return mDelineating;
}

void ReosWatershed::setDelineating( const QPolygonF &del )
{
  blockSignals( true );
  forceDelineating( del );

  if ( mArea->isDerived() )
    calculateArea();

  mRasterizedWatershedData.clear();
  mDelineatingReferenceLayer.clear();
  mAverageElevation->setInvalid();

  if ( mType == Automatic )
    mType = Manual;
  blockSignals( false );

  emit geometryChanged();
}

ReosSpatialPosition ReosWatershed::outletPosition() const
{
  if ( mType == Residual && mDownstreamWatershed )
    return mDownstreamWatershed->outletPosition();

  return mOutletPoint;
}

QPointF ReosWatershed::outletPoint( const QString &crs ) const
{
  return geographicalContext()->transformToCoordinates( outletPosition(), crs );
}

void ReosWatershed::setOutletPoint( const ReosSpatialPosition &outletPoint )
{
  if ( mType == Residual && mDownstreamWatershed )
    mDownstreamWatershed->setOutletPoint( outletPoint );
  else
    mOutletPoint = outletPoint;

  emit outletPositionChanged();
}

int ReosWatershed::upstreamWatershedCount() const
{
  int count = 0;
  for ( const std::unique_ptr<ReosWatershed> &watershed : mUpstreamWatersheds )
    count += watershed->upstreamWatershedCount() + 1;

  return count;
}

int ReosWatershed::directUpstreamWatershedCount() const
{
  return static_cast<int>( mUpstreamWatersheds.size() );
}

ReosWatershed *ReosWatershed::directUpstreamWatershed( int i ) const
{
  if ( i < 0 || i >= int( mUpstreamWatersheds.size() ) )
    return nullptr;
  return mUpstreamWatersheds.at( i ).get();
}

ReosWatershed *ReosWatershed::addUpstreamWatershed( ReosWatershed *newUpstreamWatershed, bool adjustIfNeeded )
{
  std::unique_ptr<ReosWatershed> ws( newUpstreamWatershed );

  // Remove direction data from upstream if it has direction data from the same layer (not need anymore)
  for ( std::map<QString, DirectionData>::const_iterator it = mDirectionData.begin(); it != mDirectionData.end(); ++it )
  {
    QString layerId = it->first;
    std::map<QString, DirectionData>::const_iterator upIt = ws->mDirectionData.find( layerId );
    if ( upIt != ws->mDirectionData.end() )
      ws->mDirectionData.erase( upIt );
  }

  const ReosSpatialPosition &op = ws->outletPosition();
  // Look if the added watershed is in a sub watershed
  for ( std::unique_ptr<ReosWatershed> &existingUpstream : mUpstreamWatersheds )
  {
    if ( existingUpstream->contain( op ) && existingUpstream->watershedType() != Residual )
      return existingUpstream->addUpstreamWatershed( ws.release(), adjustIfNeeded ); // let the existing watershed dealing with the new one
  }

  if ( !ws->watershedName()->isValid() && watershedName()->isValid() )
    ws->setWatershedName( watershedName()->value().append( "-%1" ).arg( mUpstreamWatersheds.size() + ( mUpstreamWatersheds.empty() ? 1 : 0 ) ) );

  ws->mDownstreamWatershed = this;
  if ( adjustIfNeeded )
    ws->fitIn( *this );

  size_t i = 1; //no consider the residual
  while ( i < mUpstreamWatersheds.size() )
  {
    std::unique_ptr<ReosWatershed> &sibling = mUpstreamWatersheds.at( i );
    if ( ws->contain( sibling->outletPosition() ) ) // the sibling is in the new watershed -> move it in the new watershed
    {
      if ( adjustIfNeeded )
        ws->extentTo( *sibling.get() );
      ws->addUpstreamWatershed( sibling.release(), false );
      mUpstreamWatersheds.erase( mUpstreamWatersheds.begin() + i );
    }
    else
    {
      if ( adjustIfNeeded )
        ws->adjust( *sibling );
      ++i;
    }
  }
  if ( mTree )
    mTree->attachWatershed( ws.get() );

  mUpstreamWatersheds.emplace_back( ws.release() );

  updateResidual();

  return mUpstreamWatersheds.back().get();
}

ReosWatershed *ReosWatershed::extractOnlyDirectUpstreamWatershed( int i )
{
  std::unique_ptr<ReosWatershed> ws( extractCompleteDirectUpstreamWatershed( i ) );

  while ( ws->directUpstreamWatershedCount() > 1 )
  {
    mUpstreamWatersheds.emplace_back( ws->extractCompleteDirectUpstreamWatershed( 1 ) );
    mUpstreamWatersheds.back()->mDownstreamWatershed = this;
  }

  ws->mUpstreamWatersheds.clear();

  updateResidual();
  return ws.release();
}

ReosWatershed *ReosWatershed::extractCompleteDirectUpstreamWatershed( int i )
{
  size_t pos = static_cast<int>( i );
  std::unique_ptr<ReosWatershed> ret;
  if ( pos > 0 && pos < mUpstreamWatersheds.size() ) // the first one is the residual watershed
  {
    ret.reset( mUpstreamWatersheds.at( i ).release() );
    mUpstreamWatersheds.erase( mUpstreamWatersheds.begin() + i );
  }

  ret->mDownstreamWatershed = nullptr;

  updateResidual();
  return ret.release();
}

ReosWatershed *ReosWatershed::upstreamWatershed( const QPolygonF &line, const QString &lineCrs, bool &ok ) const
{
  for ( const std::unique_ptr<ReosWatershed> &watershed : mUpstreamWatersheds )
  {
    assert( watershed );
    if ( watershed->watershedType() == Residual )
      continue;
    switch ( watershed->contain( line, lineCrs ) )
    {
      case ReosInclusionType::None:
        continue;
        break;
      case ReosInclusionType::Partial:
        ok = false;
        return nullptr;
        break;
      case ReosInclusionType::Total:
      {
        ReosWatershed *upstream = watershed->upstreamWatershed( line, lineCrs, ok );
        if ( upstream && ok )
          return upstream;
        else if ( !ok )
          return nullptr;

        ok = true;
        return watershed.get();
      }
      break;
    }
  }

  ok = true;
  return nullptr;
}

ReosWatershed *ReosWatershed::upstreamWatershed( const ReosSpatialPosition &point, bool excludeResidual )
{
  if ( !contain( point ) )
    return nullptr;
  for ( const std::unique_ptr<ReosWatershed> &uws : mUpstreamWatersheds )
  {
    if ( uws->contain( point ) && ( uws->watershedType() != Residual || !excludeResidual ) )
    {
      ReosWatershed *ret = uws->upstreamWatershed( point, excludeResidual );
      if ( !ret )
        return uws.get();
      return ret;
    }
  }

  return nullptr;
}

ReosWatershed *ReosWatershed::downstreamWatershed() const
{
  return mDownstreamWatershed;
}

int ReosWatershed::positionInDownstreamWatershed() const
{
  if ( !mDownstreamWatershed )
    return -1;

  for ( size_t i = 0; i < mDownstreamWatershed->mUpstreamWatersheds.size(); ++i )
  {
    if ( this == mDownstreamWatershed->mUpstreamWatersheds.at( i ).get() )
      return static_cast<int>( i );
  }

  return -1;
}

QList<ReosWatershed *> ReosWatershed::allUpstreamWatershedsFromUSToDS() const
{
  QList<ReosWatershed *> list;
  for ( const std::unique_ptr<ReosWatershed> &ws : mUpstreamWatersheds )
  {
    list.append( ws->allUpstreamWatershedsFromUSToDS() );
    list.append( ws.get() );
  }

  return list;
}

QList<ReosWatershed *> ReosWatershed::allUpstreamWatershedsFromDSToUS() const
{
  QList<ReosWatershed *> list;
  for ( const std::unique_ptr<ReosWatershed> &ws : mUpstreamWatersheds )
  {
    list.append( ws.get() );
    list.append( ws->allUpstreamWatershedsFromDSToUS() );
  }

  return list;
}

ReosInclusionType ReosWatershed::isContainedBy( const ReosWatershed &other ) const
{
  return ReosGeometryUtils::polygonIsInsidePolygon( delineating(), other.delineating() );
}

void ReosWatershed::removeDirectionData()
{
  mDirectionData.clear();
  for ( size_t i = 0; i < mUpstreamWatersheds.size(); ++i )
    mUpstreamWatersheds.at( i )->removeDirectionData();
}

void ReosWatershed::fitIn( const ReosWatershed &other )
{
  const QPolygonF &deli = delineating();
  const QPolygonF &otherDeli = other.delineating();
  if ( ReosGeometryUtils::polygonIsInsidePolygon( deli, otherDeli ) == ReosInclusionType::Partial )
  {
    const QPolygonF newDelinetating = ReosGeometryUtils::polygonFitInPolygon( deli, otherDeli );
    forceDelineating( newDelinetating );
  }

  //remove intersection with other sub watershed
  for ( const std::unique_ptr<ReosWatershed> &sibling : mUpstreamWatersheds )
  {
    if ( sibling->watershedType() != Residual )
      adjust( *sibling.get() );
  }
}

void ReosWatershed::adjust( const ReosWatershed &other )
{
  const QPolygonF &deli = delineating();
  const QPolygonF &otherDeli = other.delineating();
  if ( ReosInclusionType::Partial == isContainedBy( other ) )
  {
    const QPolygonF newDelinetating = ReosGeometryUtils::polygonCutByPolygon( deli, otherDeli );
    forceDelineating( newDelinetating );
  }
}

void ReosWatershed::extentTo( const ReosWatershed &other )
{
  const QPolygonF &deli = delineating();
  const QPolygonF &otherDeli = other.delineating();
  if ( ReosInclusionType::Partial == other.isContainedBy( *this ) )
  {
    QPolygonF newDelinetating = ReosGeometryUtils::polygonUnion( deli, otherDeli );
    forceDelineating( newDelinetating );
  }
}

QPolygonF ReosWatershed::streamPath( const QString &destinationCrs ) const
{
  return ReosGisEngine::transformToCoordinates( mStreamPathCrs, mStreamPath, destinationCrs );
}

void ReosWatershed::setStreamPath( const QPolygonF &streamPath, const QString &streamPathCrs )
{
  mStreamPath = streamPath;
  mStreamPathCrs = streamPathCrs;
  emit dataChanged();
}

ReosWatershed *ReosWatershed::residualWatershed() const
{
  if ( mUpstreamWatersheds.size() > 1 )
    return mUpstreamWatersheds.at( 0 ).get();

  return nullptr;
}

QPolygonF ReosWatershed::profile() const
{
  return mProfile;
}

void ReosWatershed::setProfile( const QPolygonF &profile )
{
  mProfile = profile;
  mSlope->updateIfNecessary();
  mDrop->updateIfNecessary();
  mLongestStreamPath->updateIfNecessary();

  emit dataChanged();
}

void ReosWatershed::setGeographicalContext( ReosGisEngine *gisEngine )
{
  mGisEngine = gisEngine;
}

ReosParameterArea *ReosWatershed::areaParameter() const
{
  return mArea;
}

ReosParameterSlope *ReosWatershed::slopeParameter() const
{
  return mSlope;
}

ReosParameterDouble *ReosWatershed::dropParameter() const
{
  return mDrop;
}

ReosParameterDouble *ReosWatershed::longestPathParameter() const
{
  return mLongestStreamPath;
}

ReosParameterDuration *ReosWatershed::concentrationTime() const
{
  return mConcentrationTimeValue;
}

ReosEncodedElement ReosWatershed::encode( const ReosEncodeContext &context ) const
{
  ReosEncodedElement ret( QStringLiteral( "watershed" ) );

  ret.addData( QStringLiteral( "type" ), mType );
  ret.addEncodedData( QStringLiteral( "extent" ), mExtent.encode() );
  ret.addData( QStringLiteral( "delineating" ), delineating() );
  ret.addEncodedData( QStringLiteral( "outlet-position" ), mOutletPoint.encode() );
  ret.addData( QStringLiteral( "downstream-line" ), mDownstreamLine );
  ret.addData( QStringLiteral( "stream-path" ), mStreamPath );
  ret.addData( QStringLiteral( "stream-path-crs" ), mStreamPathCrs );

  ret.addData( QStringLiteral( "profile" ), mProfile );
  QString effectiveCrs = crs();
  ret.addData( QStringLiteral( "wkt-crs" ), effectiveCrs );

  QList<QString> directionKeys;
  QList<QByteArray> directionExtents;
  QList<QByteArray> directionData;

  for ( auto it : mDirectionData )
  {
    directionKeys.append( it.first );
    directionExtents.append( it.second.directionExtent.encode().bytes() );
    directionData.append( it.second.directionRaster.encode().bytes() );
  }

  ret.addData( QStringLiteral( "direction-keys" ), directionKeys );
  ret.addData( QStringLiteral( "direction-extents" ), directionExtents );
  ret.addData( QStringLiteral( "direction-data" ), directionData );

  QList<QString> rasterizedKeys;
  QList<QByteArray> rasterizedExtents;
  QList<QByteArray> rasterizedData;

  for ( auto it : mRasterizedWatershedData )
  {
    rasterizedKeys.append( it.first );
    rasterizedExtents.append( it.second.rasterizedWatershedExtent.encode().bytes() );
    rasterizedData.append( it.second.rasterizedWatershed.encode().bytes() );
  }

  ret.addData( QStringLiteral( "rasterized-keys" ), rasterizedKeys );
  ret.addData( QStringLiteral( "rasterized-extents" ), rasterizedExtents );
  ret.addData( QStringLiteral( "rasterized-data" ), rasterizedData );

  ret.addData( QStringLiteral( "delineating-reference-layer" ), mDelineatingReferenceLayer );

  QList<QByteArray> upstreamWatersheds;
  for ( const std::unique_ptr<ReosWatershed> &ws : mUpstreamWatersheds )
    upstreamWatersheds.append( ws->encode( context ).bytes() );

  ret.addData( QStringLiteral( "upstream-watersheds" ), upstreamWatersheds );

  ret.addEncodedData( QStringLiteral( "name" ), mName->encode() );
  ret.addEncodedData( QStringLiteral( "area-parameter" ), mArea->encode() );
  ret.addEncodedData( QStringLiteral( "slope-parameter" ), mSlope->encode() );
  ret.addEncodedData( QStringLiteral( "longer-stream-length-parameter" ), mLongestStreamPath->encode() );
  ret.addEncodedData( QStringLiteral( "drop-parameter" ), mDrop->encode() );
  ret.addEncodedData( QStringLiteral( "average-elevation" ), mAverageElevation->encode() );

  ret.addEncodedData( QStringLiteral( "concentration-time-value" ), mConcentrationTimeValue->encode() );
  ret.addEncodedData( QStringLiteral( "concentration-time-calculation" ), mConcentrationTimeCalculation.encode() );

  ret.addEncodedData( QStringLiteral( "runoff-models" ), mRunoffModels->encode() );

  QList<ReosEncodedElement> encodedTransferFunctions;
  for ( const QString &key : mTransferFunctions.keys() )
  {
    ReosTransferFunction *tf = mTransferFunctions.value( key );
    encodedTransferFunctions.append( tf->encode() );
  }
  ret.addListEncodedData( QStringLiteral( "transfer-functions" ), encodedTransferFunctions );
  ret.addData( QStringLiteral( "current-transfer-function" ), mCurrentTransferFuntion );

  ret.addData( QStringLiteral( "used-fixed-time-step-output-hydrograph" ), mUsedConstantTimeStepForOutputHydrograph );
  ret.addEncodedData( QStringLiteral( "time-step-for-output-hydrograph" ), mTimeStepForOutputHydrograph.encode() );

  ret.addEncodedData( QStringLiteral( "gauged-hydrographs" ), mGaugedHydrographs->encode( context ) );

  return ret;
}

ReosWatershed *ReosWatershed::decode( const ReosEncodedElement &element, const ReosEncodeContext &context )
{
  if ( element.description() != QStringLiteral( "watershed" ) )
    return nullptr;

  std::unique_ptr<ReosWatershed> ws = std::make_unique<ReosWatershed>();
  int intType;
  if ( !element.getData( QStringLiteral( "type" ), intType ) )
    return nullptr;
  ws->mType = static_cast<ReosWatershed::Type>( intType );

  ws->mExtent = ReosMapExtent::decode( element.getEncodedData( QStringLiteral( "extent" ) ) );

  if ( !element.getData( QStringLiteral( "delineating" ), ws->mDelineating ) )
    return nullptr;
  if ( !element.getData( QStringLiteral( "downstream-line" ), ws->mDownstreamLine ) )
    return nullptr;
  if ( !element.getData( QStringLiteral( "stream-path" ), ws->mStreamPath ) )
    return nullptr;
  if ( !element.getData( QStringLiteral( "profile" ), ws->mProfile ) )
    return nullptr;

  if ( !element.getData( QStringLiteral( "wkt-crs" ), ws->mWktCrs ) )
    ws->mWktCrs = QString();

  QPointF outletPoint;
  if ( element.getData( QStringLiteral( "outlet-point" ), outletPoint ) )
    ws->mOutletPoint = ReosSpatialPosition( outletPoint, ws->mWktCrs );
  else
    ws->mOutletPoint = ReosSpatialPosition::decode( element.getEncodedData( QStringLiteral( "outlet-position" ) ) );

  if ( !element.getData( QStringLiteral( "stream-path-crs" ), ws->mStreamPathCrs ) )
    ws->mStreamPathCrs = ws->mOutletPoint.crs();

  QList<QString> directionKeys;
  QList<QByteArray> directionExtents;
  QList<QByteArray> directionData;
  bool directionDataPresent = true;
  directionDataPresent &= element.getData( QStringLiteral( "direction-keys" ), directionKeys );
  directionDataPresent &= element.getData( QStringLiteral( "direction-extents" ), directionExtents );
  directionDataPresent &= element.getData( QStringLiteral( "direction-data" ), directionData );

  directionDataPresent &= ( directionKeys.count() == directionExtents.count() && directionExtents.count() == directionData.count() );

  if ( directionDataPresent )
  {
    for ( int i = 0; i < directionKeys.count(); ++i )
    {
      DirectionData dirData { ReosRasterByteCompressed::decode( ReosEncodedElement( directionData.at( i ) ) ), ReosRasterExtent::decode( ReosEncodedElement( directionExtents.at( i ) ) ) };
      ws->mDirectionData.insert( { directionKeys.at( i ), dirData } );
    }
  }

  QList<QString> rasterizedKeys;
  QList<QByteArray> rasterizedExtents;
  QList<QByteArray> rasterizedData;
  bool rasterizedDataPresent = true;
  rasterizedDataPresent &= element.getData( QStringLiteral( "rasterized-keys" ), rasterizedKeys );
  rasterizedDataPresent &= element.getData( QStringLiteral( "rasterized-extents" ), rasterizedExtents );
  rasterizedDataPresent &= element.getData( QStringLiteral( "rasterized-data" ), rasterizedData );

  rasterizedDataPresent &= ( rasterizedKeys.count() == rasterizedExtents.count() && rasterizedExtents.count() == rasterizedData.count() );

  if ( rasterizedDataPresent )
  {
    for ( int i = 0; i < rasterizedKeys.count(); ++i )
    {
      RasterizedWatershedData rasterWsData { ReosRasterByteCompressed::decode( ReosEncodedElement( rasterizedData.at( i ) ) ), ReosRasterExtent::decode( ReosEncodedElement( rasterizedExtents.at( i ) ) ) };
      ws->mRasterizedWatershedData.insert( { rasterizedKeys.at( i ), rasterWsData } );
    }
  }

  element.getData( QStringLiteral( "delineating-reference-layer" ), ws->mDelineatingReferenceLayer );

  QList<QByteArray> upstreamWatersheds;

  if ( !element.getData( QStringLiteral( "upstream-watersheds" ), upstreamWatersheds ) )
    return nullptr;

  for ( const QByteArray &ba : upstreamWatersheds )
  {
    std::unique_ptr<ReosWatershed> uws( ReosWatershed::decode( ReosEncodedElement( ba ), context ) );
    if ( uws )
    {
      uws->mDownstreamWatershed = ws.get();
      ws->mUpstreamWatersheds.emplace_back( uws.release() );
    }
  }

  if ( ws->mArea )
  {
    ws->mArea->deleteLater();
    ws->mArea = ReosParameterArea::decode( element.getEncodedData( QStringLiteral( "area-parameter" ) ), true, ws->mArea->name(), ws.get() );
  }

  if ( ws->mSlope )
  {
    ws->mSlope->deleteLater();
    ws->mSlope = ReosParameterSlope::decode( element.getEncodedData( QStringLiteral( "slope-parameter" ) ), true, ws->slopeParameter()->name(), ws.get() );
  }

  if ( ws->mLongestStreamPath )
  {
    ws->mLongestStreamPath->deleteLater();
    ws->mLongestStreamPath = ReosParameterDouble::decode( element.getEncodedData( QStringLiteral( "longer-stream-length-parameter" ) ), true, ws->mLongestStreamPath->name(), ws.get() );
  }

  if ( ws->mDrop )
  {
    ws->mDrop->deleteLater();
    ws->mDrop = ReosParameterDouble::decode( element.getEncodedData( QStringLiteral( "drop-parameter" ) ), true, ws->mDrop->name(), ws.get() );
  }

  if ( ws->mAverageElevation )
  {
    ws->mAverageElevation->deleteLater();
    ws->mAverageElevation = ReosParameterDouble::decode( element.getEncodedData( QStringLiteral( "average-elevation" ) ), true, ws->mAverageElevation->name(), ws.get() );
  }

  if ( ws->mName )
  {
    ws->mName->deleteLater();
    ws->mName = ReosParameterString::decode( element.getEncodedData( QStringLiteral( "name" ) ), false, ws->mName->name(), ws.get() );
  }

  if ( ws->mConcentrationTimeValue )
  {
    ws->mConcentrationTimeValue->deleteLater();
    ws->mConcentrationTimeValue = ReosParameterDuration::decode( element.getEncodedData( QStringLiteral( "concentration-time-value" ) ), true, ws->mConcentrationTimeValue->name(), ws.get() );
  }

  ws->mConcentrationTimeCalculation = ReosConcentrationTimeCalculation::decode( element.getEncodedData( QStringLiteral( "concentration-time-calculation" ) ) );

  ws->mRunoffModels->decode( element.getEncodedData( QStringLiteral( "runoff-models" ) ) );

  if ( ReosTransferFunctionFactories::isInstantiate() )
  {
    const QList<ReosEncodedElement> encodedTransferFunctions = element.getListEncodedData( QStringLiteral( "transfer-functions" ) );
    for ( const ReosEncodedElement &elem : encodedTransferFunctions )
    {
      std::unique_ptr<ReosTransferFunction> tf( ReosTransferFunctionFactories::instance()->createTransferFunction( elem, ws.get() ) );
      if ( tf )
      {
        QString type = tf->type();
        ws->mTransferFunctions[type] = tf.release();
      }
    }
  }

  element.getData( QStringLiteral( "current-transfer-function" ), ws->mCurrentTransferFuntion );

  //* to ensure backward compatibility with version 2.2
  if ( ws->mCurrentTransferFuntion == QStringLiteral( "transfer-function-nash-unit-hydrograph" ) )
    ws->mCurrentTransferFuntion = ReosTransferFunctionNashUnitHydrograph::staticType();
  else if ( ws->mCurrentTransferFuntion == QStringLiteral( "transfer-function-scs-unit-hydrograph" ) )
    ws->mCurrentTransferFuntion = ReosTransferFunctionSCSUnitHydrograph::staticType();
  else if ( ws->mCurrentTransferFuntion == QStringLiteral( "transfer-function-generalized-rational-method" ) )
    ws->mCurrentTransferFuntion = ReosTransferFunctionGeneralizedRationalMethod::staticType();
  else if ( ws->mCurrentTransferFuntion == QStringLiteral( "transfer-function-linear-reservoir" ) )
    ws->mCurrentTransferFuntion = ReosTransferFunctionLinearReservoir::staticType();
  //***

  element.getData( QStringLiteral( "used-fixed-time-step-output-hydrograph" ), ws->mUsedConstantTimeStepForOutputHydrograph );
  ws->mTimeStepForOutputHydrograph = ReosDuration::decode( element.getEncodedData( QStringLiteral( "time-step-for-output-hydrograph" ) ) );

  ws->mGaugedHydrographs->decode( element.getEncodedData( QStringLiteral( "gauged-hydrographs" ) ), context );

  ws->connectParameters();

  return ws.release();
}

bool ReosWatershed::operator==( const ReosWatershed &other ) const
{
  if ( mType != other.mType )
    return false;

  if ( mName->value() != other.mName->value() )
    return false;

  if ( mExtent != other.mExtent )
    return false;
  if ( delineating() != other.delineating() )
    return false;
  if ( mOutletPoint != other.mOutletPoint )
    return false;
  if ( mDownstreamLine != other.mDownstreamLine )
    return false;
  if ( mStreamPath != other.mStreamPath )
    return false;

  if ( mProfile != other.mProfile )
    return false;

  if ( mDirectionData.size() != other.mDirectionData.size() )
    return false;

  for ( auto it : mDirectionData )
  {
    QString key = it.first;

    if ( other.mDirectionData.find( key ) == other.mDirectionData.end() )
      return false;

    auto otherIt = other.mDirectionData.find( key );

    if ( it.second.directionExtent != otherIt->second.directionExtent )
      return false;

    if ( it.second.directionRaster != otherIt->second.directionRaster )
      return false;
  }

  return true;
}

void ReosWatershed::init()
{
  mName = new ReosParameterString( tr( "Watershed name" ), false, this );
  mArea = new ReosParameterArea( tr( "Watershed area" ), true, this );
  mSlope = new ReosParameterSlope( tr( "Average slope" ), true, this );
  mDrop = new ReosParameterDouble( tr( "Drop" ), true, this );
  mLongestStreamPath = new ReosParameterDouble( tr( "Longest stream path" ), true, this );
  mAverageElevation = new ReosParameterDouble( tr( "Average elevation" ), true, this );
  mConcentrationTimeValue = new ReosParameterDuration( tr( "Concentration time" ), true, this );

  mRunoffModels = new ReosRunoffModelsGroup( this );
  connect( mRunoffModels, &ReosRunoffModelsGroup::dataChanged, this, &ReosDataObject::dataChanged );

  mGaugedHydrographs = new ReosHydrographsStore( this );
  connect( mGaugedHydrographs, &ReosHydrographsStore::hydrographChanged, this, &ReosDataObject::dataChanged );
  connect( mGaugedHydrographs, &ReosHydrographsStore::dataChanged, this, &ReosDataObject::dataChanged );
  connectParameters();
}

void ReosWatershed::forceDelineating( const QPolygonF &deli )
{
  if ( mTree )
    mTree->polygonWatershed()->addWatershed( deli, mTree->crs(), id(), name(), watershedType() );
  else
    mDelineating = deli;
}

void ReosWatershed::connectParameters()
{
  // calculation of parameters
  connect( mArea, &ReosParameter::needCalculation, this, &ReosWatershed::calculateArea );
  connect( mSlope, &ReosParameter::needCalculation, this, &ReosWatershed::calculateSlope );
  connect( mDrop, &ReosParameter::needCalculation, this, &ReosWatershed::calculateDrop );
  connect( mLongestStreamPath, &ReosParameter::needCalculation, this, &ReosWatershed::calculateLongerPath );
  connect( mConcentrationTimeValue, &ReosParameterDuration::needCalculation, this, &ReosWatershed::calculateConcentrationTime );
  connect( mAverageElevation, &ReosParameterDuration::needCalculation, this, &ReosWatershed::calculateAverageElevation );

  // updating concentration time after parameters changed
  connect( mArea, &ReosParameter::valueChanged, mConcentrationTimeValue, &ReosParameter::updateIfNecessary );
  connect( mSlope, &ReosParameter::valueChanged, mConcentrationTimeValue, &ReosParameter::updateIfNecessary );
  connect( mDrop, &ReosParameter::valueChanged, mConcentrationTimeValue, &ReosParameter::updateIfNecessary );
  connect( mLongestStreamPath, &ReosParameter::valueChanged, mConcentrationTimeValue, &ReosParameter::updateIfNecessary );
  connect( mAverageElevation, &ReosParameter::valueChanged, mConcentrationTimeValue, &ReosParameter::updateIfNecessary );


  // Propagate change outside the watershed
  connect( mArea, &ReosParameter::valueChanged, this, &ReosWatershed::geometryChanged );
  connect( mSlope, &ReosParameter::valueChanged, this, &ReosWatershed::geometryChanged );
  connect( mDrop, &ReosParameter::valueChanged, this, &ReosWatershed::geometryChanged );
  connect( mLongestStreamPath, &ReosParameter::valueChanged, this, &ReosWatershed::geometryChanged );
  connect( mAverageElevation, &ReosParameter::valueChanged, this, &ReosWatershed::geometryChanged );
  connect( mConcentrationTimeValue, &ReosParameterDuration::valueChanged, this, &ReosDataObject::dataChanged );
}

QPolygonF ReosWatershed::downstreamLine() const
{
  return mDownstreamLine;
}

void ReosWatershed::updateResidual()
{
  if ( mUpstreamWatersheds.empty() )
    return;

  if ( mUpstreamWatersheds.size() == 1 && mUpstreamWatersheds.at( 0 )->watershedType() == ReosWatershed::Residual )
  {
    mUpstreamWatersheds.clear(); //only one, the residual completly alone --> remove
    return;
  }

  if ( mUpstreamWatersheds.at( 0 )->watershedType() != ReosWatershed::Residual )
  {
    mUpstreamWatersheds.emplace( mUpstreamWatersheds.begin(), new ReosWatershed( QPolygonF(), ReosSpatialPosition(), Residual ) );
    mUpstreamWatersheds[0]->mDownstreamWatershed = this;
  }

  //Calculate the residual delineating
  QList<QPolygonF> upstreamDelineatings;
  for ( size_t i = 1; i < mUpstreamWatersheds.size(); ++i )
    upstreamDelineatings.append( mUpstreamWatersheds[i]->delineating( crs() ) );
  QPolygonF residualDelineating = ReosGeometryUtils::polygonCutByPolygons( delineating( crs() ), upstreamDelineatings );


  mUpstreamWatersheds[0]->setDelineating( residualDelineating );
  mUpstreamWatersheds[0]->mExtent = ReosMapExtent( residualDelineating );
  mUpstreamWatersheds[0]->mExtent.setCrs( crs() );
  mUpstreamWatersheds[0]->mWktCrs = crs();
  mUpstreamWatersheds[0]->mName->setValue( mName->value() + QObject::tr( " residual" ) );
  mUpstreamWatersheds[0]->mDownstreamWatershed = this;
  mUpstreamWatersheds[0]->mDownstreamLine = mDownstreamLine;

  if ( mUpstreamWatersheds[0]->mArea->isDerived() )
    mUpstreamWatersheds[0]->mArea->askForDerivation();
}

void ReosWatershed::calculateArea()
{
  ReosGisEngine *engine = geographicalContext();
  if ( engine )
    mArea->setDerivedValue( engine->polygonArea( delineating(), crs() ) );
  else
  {
    if ( crs().isEmpty() )
      mArea->setDerivedValue( ReosGeometryUtils::area( delineating() ) );
    else
      mArea->setDerivedValue( ReosGisEngine::polygonAreaWithCrs( delineating(), crs() ) );
  }
}

void ReosWatershed::calculateSlope()
{
  if ( mProfile.count() < 2 )
  {
    mSlope->setInvalid();
    return;
  }

  double length = 0;
  double totalDenom = 0;

  for ( int i = 0; i < mProfile.size() - 1; ++i )
  {
    const QPointF &p1 = mProfile.at( i );
    const QPointF &p2 = mProfile.at( i + 1 );
    double dx = fabs( p1.x() - p2.x() );
    double dy = fabs( p1.y() - p2.y() );
    double dl = sqrt( std::pow( dx, 2 ) + pow( dy, 2 ) );
    double sl = dy / dx;
    length += dl;
    totalDenom += dl / sqrt( sl );
  }

  double averageSlope = pow( length / totalDenom, 2 );

  mSlope->setDerivedValue( averageSlope );
}

void ReosWatershed::calculateLongerPath()
{
  if ( mProfile.count() < 2 )
  {
    mLongestStreamPath->setInvalid();
    return;
  }

  double length = 0;
  for ( int i = 0; i < mProfile.size() - 1; ++i )
  {
    const QPointF &p1 = mProfile.at( i );
    const QPointF &p2 = mProfile.at( i + 1 );
    double dx = fabs( p1.x() - p2.x() );
    double dy = fabs( p1.y() - p2.y() );
    double dl = sqrt( std::pow( dx, 2 ) + pow( dy, 2 ) );
    length += dl;
  }

  mLongestStreamPath->setDerivedValue( length );
}

void ReosWatershed::calculateDrop()
{
  if ( mProfile.count() > 1 )
    mDrop->setDerivedValue( std::abs( mProfile.first().y() - mProfile.last().y() ) );
  else
    mDrop->setInvalid();
}

void ReosWatershed::calculateConcentrationTime()
{
  if ( !ReosConcentrationTimeFormulasRegistery::isInstantiate() )
    return;

  blockSignals( true );

  ReosConcentrationTimeFormula::Parameters param;
  param.area = mArea->value();
  param.drop = mDrop->value();
  param.length = longestPathParameter()->value();
  param.slope = slopeParameter()->value();
  if ( mProfile.isEmpty() )
    param.relativeAverageElevation = averageElevationParameter()->value();
  else
    param.relativeAverageElevation = averageElevationParameter()->value() - mProfile.last().y();

  if ( !mConcentrationTimeCalculation.alreadyCalculated() && mConcentrationTimeCalculation.activeFormulas().isEmpty() )
  {
    QStringList allFormulas = ReosConcentrationTimeFormulasRegistery::instance()->formulasList();
    QStringList selectedFormulas;
    for ( const QString &f : allFormulas )
    {
      if ( ReosConcentrationTimeFormulasRegistery::instance()->formula( f )->isInValidityDomain( param ) )
        selectedFormulas.append( f );
    }
    mConcentrationTimeCalculation.setActiveFormula( selectedFormulas );
  }

  ReosDuration::Unit unit = ReosDuration::hour;
  bool keepUnit = mConcentrationTimeValue->isValid();
  if ( keepUnit )
    unit = mConcentrationTimeValue->value().unit();

  blockSignals( false );
  ReosDuration time = mConcentrationTimeCalculation.concentrationTime( param );
  mConcentrationTimeValue->setDerivedValue( time );
  if ( time == ReosDuration() )
    mConcentrationTimeValue->setInvalid();
  if ( keepUnit )
    mConcentrationTimeValue->changeUnit( unit );

  if ( mConcentrationTimeValue->isValid() )
    mConcentrationTimeCalculation.setAlreadyCalculated( true );
}

void ReosWatershed::calculateAverageElevation()
{
  ReosGisEngine *gisEngine = geographicalContext();
  std::unique_ptr<ReosDigitalElevationModelRaster> dem;
  dem.reset( gisEngine->getTopDigitalElevationModel() );

  if ( !dem )
    gisEngine->error( tr( "Unable to calculate average elevation for watershed \"%1\" : no DEM available" ).arg( watershedName()->value() ) );
  else
    gisEngine->message( tr( "Average elevation calculation for watershed \"%1\" with DEM \"%2\"" ).arg( watershedName()->value(), gisEngine->layerName( dem->source() ) ) );

  double gridResult = 0;

  if ( mType == Automatic && dem && !mDelineatingReferenceLayer.isEmpty() && mDelineatingReferenceLayer == dem->source() )
  {
    auto it = mRasterizedWatershedData.find( mDelineatingReferenceLayer );
    if ( it != mRasterizedWatershedData.end() )
    {
      ReosRasterWatershed::Watershed rasterizedWatershed = it->second.rasterizedWatershed.uncompressRaster();
      gridResult = dem->averageElevationOnGrid( rasterizedWatershed, it->second.rasterizedWatershedExtent );
    }

    mAverageElevation->setDerivedValue( gridResult );
  }
  else if ( dem )
  {
    mAverageElevation->setDerivedValue( dem->averageElevationInPolygon( delineating(), crs() ) );
  }
  else
  {
    mAverageElevation->setInvalid();
  }
}

ReosParameterDouble *ReosWatershed::averageElevationParameter() const
{
  return mAverageElevation;
}

ReosArea ReosWatershed::area() const
{
  mArea->updateIfNecessary();
  return mArea->value();
}

ReosConcentrationTimeCalculation ReosWatershed::concentrationTimeCalculation() const
{
  return mConcentrationTimeCalculation;
}

void ReosWatershed::setConcentrationTimeCalculation( const ReosConcentrationTimeCalculation &concentrationTimeCalculation )
{
  mConcentrationTimeCalculation = concentrationTimeCalculation;
}

ReosGisEngine *ReosWatershed::geographicalContext() const
{
  if ( mGisEngine )
    return mGisEngine;

  if ( mDownstreamWatershed )
    return mDownstreamWatershed->geographicalContext();

  return nullptr;
}

ReosHydrographsStore *ReosWatershed::gaugedHydrographs() const
{
  return mGaugedHydrographs;
}

QString ReosWatershed::crs() const
{
  if ( mTree )
    return mTree->crs();

  if ( mWktCrs.isEmpty() )
  {
    if ( mDownstreamWatershed )
    {
      const QString dsCrs = mDownstreamWatershed->crs();
      if ( !dsCrs.isEmpty() )
        return mDownstreamWatershed->crs();
    }

    if ( mGisEngine )
      return mGisEngine->crs();

    if ( mDownstreamWatershed )
      return mDownstreamWatershed->geographicalContext()->crs();
  }

  return mWktCrs;
}

ReosDuration ReosWatershed::timeStepForOutputHydrograph() const
{
  return mTimeStepForOutputHydrograph;
}

void ReosWatershed::setTimeStepForOutputHydrograph( const ReosDuration &timeStepForOutputHydrograph )
{
  mTimeStepForOutputHydrograph = timeStepForOutputHydrograph;
}

bool ReosWatershed::usedConstantTimeStepForOutputHydrograph() const
{
  return mUsedConstantTimeStepForOutputHydrograph;
}

void ReosWatershed::setUsedConstantTimeStepForOutputHydrograph( bool usedFixedTimeStepForOutputHydrograph )
{
  mUsedConstantTimeStepForOutputHydrograph = usedFixedTimeStepForOutputHydrograph;
}

ReosRunoffModelsGroup *ReosWatershed::runoffModels() const
{
  return mRunoffModels;
}

ReosTransferFunction *ReosWatershed::currentTransferFunction() const
{
  if ( !mTransferFunctions.contains( mCurrentTransferFuntion ) )
    return nullptr;

  return mTransferFunctions[mCurrentTransferFuntion];
}

void ReosWatershed::setCurrentTransferFunction( const QString &type )
{
  if ( !mTransferFunctions.contains( type ) )
  {
    if ( ReosTransferFunctionFactories::isInstantiate() )
      mTransferFunctions[type] = ReosTransferFunctionFactories::instance()->createTransferFunction( type, this );
  }

  if ( type != mCurrentTransferFuntion )
  {
    mCurrentTransferFuntion = type;
    emit dataChanged();
  }
}
