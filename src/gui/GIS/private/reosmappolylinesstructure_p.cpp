/***************************************************************************
  reosmappolylinesstructure_p.cpp - ReosMapPolylinesStructure_p

 ---------------------
 begin                : 12.1.2022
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
#include "reosmappolylinesstructure_p.h"
#include <qgsmapcanvas.h>

#include "reospolylinesstructure.h"
#include "reosmapextent.h"
#include "reosstyleregistery.h"

ReosMapPolylinesStructure_p::ReosMapPolylinesStructure_p( QgsMapCanvas *canvas )
  : ReosMapItem_p( canvas )
{}

ReosMapItem_p *ReosMapPolylinesStructure_p::clone()
{
  return nullptr;
}

QPointF ReosMapPolylinesStructure_p::mapPos() const
{
  ReosMapExtent extent = mStructure->extent( crs() );
  return QPointF( extent.xMapMin(), extent.yMapMin() );
}

void ReosMapPolylinesStructure_p::setLineWidth( double width )
{
  mExterior->setWidth( width );
  mLines->setWidth( width );
}

void ReosMapPolylinesStructure_p::updatePosition()
{
  prepareGeometryChange();
  mOriginInView = toCanvasCoordinates( mapPos() );
  QgsRectangle extent = mMapCanvas->extent();
  const QString &destCrs = crs();


  if ( mExterior )
    mExterior->updatePosition( mStructure, this, destCrs, extent );
  if ( mLines )
    mLines->updatePosition( mStructure, this, destCrs, extent );
  if ( mHolePoints )
    mHolePoints->updatePosition( mStructure, this, destCrs );
}

void ReosMapPolylinesStructure_p::setStructure( ReosPolylinesStructure *structure )
{
  mStructure = structure;
  mExterior = new ReosMapStructureExteriorItem( this );
  mLines = new ReosMapStructureLinesItem( this );
  mHolePoints = new ReosMapStructureHolePointsItem( this );

  mHolePoints->setZValue( 30 );
  mExterior->setZValue( 20 );
  mLines->setZValue( 10 );

  updatePosition();
}

void ReosMapPolylinesStructure_p::paint( QPainter *painter )
{}

ReosMapStructureExteriorItem::ReosMapStructureExteriorItem( ReosMapPolylinesStructure_p *parent )
  : QGraphicsItem( parent )
{
  setZValue( 10 );
}

void ReosMapStructureExteriorItem::updatePosition(
  const ReosPolylinesStructure *structure,
  ReosMapPolylinesStructure_p *parent,
  const QString &destinationCrs,
  const QgsRectangle &extent )
{
  prepareGeometryChange();
  mPolyInLocalView.clear();
  mIsCondition.clear();
  mIsSelected.clear();
  mIsInView.clear();
  const QgsGeometry extentGeom = QgsGeometry::fromRect( extent );
  const QPolygonF boundaryPolygon = structure->boundary( destinationCrs );

  //mIsCondition.reserve( boundaryPolygon.count() );
  QPointF prevPt = boundaryPolygon.last();
  QPointF prevPtinView = parent->toCanvasCoordinates( prevPt );
  bool prevInView = QgsGeometry::fromPolylineXY( { QgsPointXY( prevPt ), QgsPointXY( boundaryPolygon.first() ) } ).intersects( extent );
  qsizetype count = boundaryPolygon.count();
  double distLimit = mWidth * mWidth;
  for ( int i = 0; i < boundaryPolygon.count(); ++i )
  {
    const QPointF &pt = boundaryPolygon.at( i );
    const QPointF &nextPt = boundaryPolygon.at( ( i + 1 ) % count );
    const QgsGeometry seg = QgsGeometry::fromPolylineXY( { QgsPointXY( pt ), QgsPointXY( nextPt ) } );
    bool segInView = seg.intersects( extent );
    if ( segInView || prevInView )
    {
      const QPointF &ptInView = parent->toCanvasCoordinates( pt );
      double dist = std::pow( ptInView.x() - prevPtinView.x(), 2 ) + std::pow( ptInView.y() - prevPtinView.y(), 2 );
      if ( dist > distLimit )
      {
        mPolyInLocalView.append( ptInView );
        QString classId = structure->boundaryClassId( i );
        mIsCondition.append( !classId.isEmpty() );
        mIsSelected.append( classId == structure->selectedClass() );
        mIsInView.append( segInView );
      }
      prevPtinView = ptInView;
      prevInView = segInView;
    }
    else
    {
      mPolyInLocalView.append( QPointF() );
      mIsCondition.append( false );
      mIsSelected.append( false );
      mIsInView.append( false );
    }
    prevPt = pt;
  }

  mBBox = mPolyInLocalView.boundingRect().adjusted( -5, -5, 5, 5 );
}

QRectF ReosMapStructureExteriorItem::boundingRect() const
{
  return mBBox;
}

void ReosMapStructureExteriorItem::paint( QPainter *painter, const QStyleOptionGraphicsItem *, QWidget * )
{
  painter->save();
  painter->setRenderHint( QPainter::Antialiasing, true );
  QPen pen;

  int polySize = mPolyInLocalView.count();
  for ( int i = 0; i < polySize; ++i )
  {
    if ( mIsInView.at( i ) )
    {
      if ( mIsCondition.at( i ) )
      {
        QLineF line( mPolyInLocalView.at( i ), mPolyInLocalView.at( ( i + 1 ) % polySize ) );

        pen.setColor( ReosStyleRegistery::instance()->blueReos() );
        pen.setWidthF( mWidth );
        painter->setPen( pen );
        painter->drawLine( line );

        pen.setWidthF( mWidth / 5 * 3 );
        if ( mIsSelected.at( i ) )
          pen.setColor( Qt::red );
        else
          pen.setColor( Qt::gray );
        painter->setPen( pen );

        painter->drawLine( line );
        QBrush brush;
        if ( mIsSelected.at( i ) )
          brush.setColor( Qt::red );
        else
          brush.setColor( Qt::gray );

        brush.setStyle( Qt::SolidPattern );
        pen.setColor( ReosStyleRegistery::instance()->blueReos() );
        pen.setWidth( mWidth / 5 * 3 );
        painter->setBrush( brush );
        painter->setPen( pen );

        painter->drawEllipse( line.p1(), mWidth / 5 * 4, mWidth / 5 * 4 );
        painter->drawEllipse( line.p2(), mWidth / 5 * 4, mWidth / 5 * 4 );
      }
      else
        continue;
    }
    else
      continue;
  }

  painter->restore();
}

void ReosMapStructureExteriorItem::setWidth( double width )
{
  mWidth = width;
  update();
}

ReosMapStructureLinesItem::ReosMapStructureLinesItem( ReosMapPolylinesStructure_p *parent )
  : QGraphicsItem( parent )
{
  setZValue( 10 );
}

void ReosMapStructureLinesItem::updatePosition( const ReosPolylinesStructure *structure, ReosMapPolylinesStructure_p *parent, const QString &destinationCrs, const QgsRectangle &destExtent )
{
  prepareGeometryChange();
  mLinesInLocalView.clear();

  const QVector<QLineF> &mRawLines = structure->rawLines( destinationCrs );
  QgsRectangle extent;

  for ( const QLineF &line : mRawLines )
  {
    const QgsGeometry lineGeom = QgsGeometry::fromPolylineXY( { QgsPointXY( line.p1() ), QgsPointXY( line.p2() ) } );
    if ( lineGeom.intersects( destExtent ) )
    {
      const QLineF lineInView( parent->toCanvasCoordinates( line.p1() ), parent->toCanvasCoordinates( line.p2() ) );
      mLinesInLocalView.append( lineInView );
      extent.include( mLinesInLocalView.last().p1() );
      extent.include( mLinesInLocalView.last().p2() );
    }
  }
  mBBox = extent.toRectF().adjusted( -5, -5, 5, 5 );
}

QRectF ReosMapStructureLinesItem::boundingRect() const
{
  return mBBox;
}

void ReosMapStructureLinesItem::paint( QPainter *painter, const QStyleOptionGraphicsItem *, QWidget * )
{
  painter->save();

  painter->setRenderHint( QPainter::Antialiasing, true );
  QPen pen;
  pen.setColor( ReosStyleRegistery::instance()->orangeReos() );
  pen.setWidthF( mWidth );
  painter->setPen( pen );
  for ( const QLineF &line : std::as_const( mLinesInLocalView ) )
    painter->drawLine( line );

  pen.setColor( Qt::gray );
  pen.setWidthF( mWidth / 5 * 2 );
  painter->setPen( pen );
  for ( const QLineF &line : std::as_const( mLinesInLocalView ) )
    painter->drawLine( line );

  QBrush brush;
  brush.setColor( Qt::gray );
  brush.setStyle( Qt::SolidPattern );
  pen.setColor( ReosStyleRegistery::instance()->orangeReos( 100 ) );
  pen.setWidth( mWidth / 5 * 2 );
  painter->setBrush( brush );
  painter->setPen( pen );

  for ( const QLineF &line : std::as_const( mLinesInLocalView ) )
  {
    const QPointF &pt1 = line.p1();
    painter->drawEllipse( pt1, mWidth / 5 * 4, mWidth / 5 * 4 );
    const QPointF &pt2 = line.p2();
    painter->drawEllipse( pt2, mWidth / 5 * 4, mWidth / 5 * 4 );
  }

  painter->restore();
}

void ReosMapStructureLinesItem::setWidth( double width )
{
  mWidth = width;
}

ReosMapStructureHolePointsItem::ReosMapStructureHolePointsItem( ReosMapPolylinesStructure_p *parent )
  : QGraphicsItem( parent )
{
  setZValue( 11 );
}

void ReosMapStructureHolePointsItem::updatePosition( const ReosPolylinesStructure *structure, ReosMapPolylinesStructure_p *parent, const QString &destinationCrs )
{
  prepareGeometryChange();
  const QList<ReosHolePoint> points = structure->holePoints( destinationCrs );
  mViewPoints.clear();
  mPointValidity.clear();  
  mViewPoints.reserve( points.count() );
  mPointValidity.reserve( points.count() );
  QgsRectangle extent;
  extent.setNull();

  for ( const ReosHolePoint &pt : points )
  {
    const QPointF vp = parent->toCanvasCoordinates( pt.position );
    mViewPoints.append( vp );
    extent.include( vp );
    mPointValidity.append( pt.valid );
  }
  mBBox = extent.toRectF().adjusted( -8, -8, 8, 8 );
}

QRectF ReosMapStructureHolePointsItem::boundingRect() const
{
  return mBBox;
}

void ReosMapStructureHolePointsItem::paint( QPainter *painter, const QStyleOptionGraphicsItem *, QWidget * )
{
  painter->save();

  painter->setRenderHint( QPainter::Antialiasing, true );
  QPen pen;
  QBrush brush;
  brush.setStyle( Qt::SolidPattern );
  pen.setStyle( Qt::NoPen );
  painter->setPen( pen );

  for ( int i = 0; i < mViewPoints.count(); ++i )
  {
    const QPointF &pt = mViewPoints.at( i );

    if ( mPointValidity.at( i ) )
    {
      brush.setColor( ReosStyleRegistery::instance()->orangeReos() );
    }
    else
    {
      brush.setColor( Qt::red );
    }

    painter->setBrush( brush );
    painter->drawEllipse( pt, 8, 8 );
    brush.setColor( Qt::black );
    painter->setBrush( brush );
    painter->drawEllipse( pt, 3, 3 );
  }

  painter->restore();
}
