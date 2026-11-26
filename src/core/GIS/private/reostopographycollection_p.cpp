/***************************************************************************
  reostopographycollection_p.cpp - ReosTopographyCollection_p

 ---------------------
 begin                : 28.2.2022
 copyright            : (C) 2022 by Vincent Cloarec
 email                : vcloarec at gmail dot com
 ***************************************************************************
 *                                                                         *
 *   This program is free software; you can redistribute it and/or modify  *
 *   it under the terms of the GNU General Public License as published by  *
 *   the Free Software Foundation; either version 2 of the License, or     *
 *   (at your option) any later version.                                   *
 *                                                                         *
 ***************************************************************************/
#include "reostopographycollection_p.h"

#include "reosdigitalelevationmodel_p.h"
#include "reosgisengine.h"

ReosTopographyCollection_p::ReosTopographyCollection_p( ReosGisEngine *gisEngine, QObject *parent )
  : ReosTopographyCollection( gisEngine, parent )
{}

ReosTopographyCollection_p::ReosTopographyCollection_p( const ReosEncodedElement &element, ReosGisEngine *gisEngine, QObject *parent )
  : ReosTopographyCollection( element, gisEngine, parent )
{}

void ReosTopographyCollection_p::prepare( const QString &sourceCrs ) const
{
  QgsCoordinateReferenceSystem sourceCrsQgs( sourceCrs );
  prepare_p( sourceCrsQgs );
}

double ReosTopographyCollection_p::elevationAt( const QPointF &point ) const
{
  QgsPointXY pointQgs( point );
  return elevationAt_p( pointQgs );
}

void ReosTopographyCollection_p::clean() const
{
  clean_p();
}

void ReosTopographyCollection_p::prepare_p( const QgsCoordinateReferenceSystem &sourceCrs ) const
{
  clean_p();

  for ( size_t i = 0; i < mTopographyDescriptions.size(); ++i )
  {
    ReosTopographyDescription *description = mTopographyDescriptions.at( i ).get();
    std::unique_ptr<ReosDigitalElevationModel_p> dem( dynamic_cast<ReosDigitalElevationModel_p *>( description->createDem( mGisEngine ) ) );
    if ( dem )
    {
      mDems.emplace_back( dem.release() );
      mTransforms.append( mDems.back()->transformToDem( sourceCrs ) );
    }
  }
}

double ReosTopographyCollection_p::elevationAt_p( const QgsPointXY &point ) const
{
  if ( mDems.empty() )
    return 0;

  for ( size_t i = 0; i < mDems.size(); ++i )
  {
    double value = mDems.at( i )->elevationAt( point, mTransforms.at( int( i ) ) );
    if ( !std::isnan( value ) )
      return value;
  }

  return std::numeric_limits<double>::quiet_NaN();
}

void ReosTopographyCollection_p::clean_p() const
{
  mDems.clear();
  mTransforms.clear();
}
