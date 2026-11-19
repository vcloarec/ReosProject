/***************************************************************************
  reostelemacboundaries.h - ReosTelemacBoundaries

 ---------------------
 begin                : 4.10.2026
 copyright            : (C) 2026 by Vincent Cloarec
 email                : vcloarec at gmail dot com
 ***************************************************************************
 *                                                                         *
 *   This program is free software; you can redistribute it and/or modify  *
 *   it under the terms of the GNU General Public License as published by  *
 *   the Free Software Foundation; either version 2 of the License, or     *
 *   (at your option) any later version.                                   *
 *                                                                         *
 ***************************************************************************/

#include "reostelemacboundaries.h"

#include <QFile>
#include <QTextStream>
#include <QRegularExpression>

#include "reosmesh.h"

ReosTelemacBoundaries::ReosTelemacBoundaries( ReosMesh *mesh, const QString &boudaryFilePath )
{
  if ( !boudaryFilePath.isEmpty() )
  {
    QMap<int, int> verticesToTelemacIndex;
    mTelemacBoundaryVertex = populateTelemacBoundaryVertexFromFile( boudaryFilePath, verticesToTelemacIndex );

    QList<int> allVertices;
    for ( const TelemacBoundaryLine &bound : std::as_const( mTelemacBoundaryVertex ) )
      allVertices.append( bound.vertIndex - 1 );

    QList<int> exteriorVerticesIndex;
    QList<QList<int>> holesVerticesIndex;
    resolveExteriorAndHoles( mesh, allVertices, mTelemacBoundaryVertex, exteriorVerticesIndex, holesVerticesIndex );

    populateEnvelopFromTelemacBoundaryVertex( mesh,
                                              mTelemacBoundaryVertex,
                                              exteriorVerticesIndex,
                                              holesVerticesIndex,
                                              verticesToTelemacIndex,
                                              mBoundarySegmentVertices,
                                              mHoleSegmentVertices,
                                              mBoundaryConditionTypes,
                                              mLiquidDomainSegmentIndex,
                                              mEnvelop,
                                              mHoles );
  }
}

ReosTelemacBoundaries::ReosTelemacBoundaries( ReosMesh *mesh, QVector<ReosBoundaryConditionVertices> boundariesVertices )
{
  // constraint for TElEMAC:
  // - Start from the vertices with X+Y is minimum
  // - counterclockwise

  if ( !mesh )
    return;
  //First find the segment that start with min(X+Y) and the Y min (X min if tied) to find the direction
  int startSegmentIndex = 0;
  double xpy = std::numeric_limits<double>::max();
  int minYSgementIndex = 0;
  double yMin = std::numeric_limits<double>::max();
  double assocXMin = std::numeric_limits<double>::max();
  int segCount = boundariesVertices.count();
  for ( int i = 0; i < segCount; ++i )
  {
    const QVector<int> segVertices = boundariesVertices.at( i ).verticesIndex;
    int vertCount = segVertices.count();
    if ( vertCount == 0 )
      continue;
    const QPointF vert = mesh->vertexPosition( segVertices.first() );
    double x = vert.x();
    double y = vert.y();
    double xy = x + y;
    if ( xy < xpy )
    {
      xpy = xy;
      startSegmentIndex = i;
    }

    if ( y < yMin || ( y == yMin && x < assocXMin ) )
    {
      minYSgementIndex = i;
      yMin = y;
      assocXMin = x;
    }
  }

  //find the direction
  const QVector<int> &seg = boundariesVertices.at( minYSgementIndex ).verticesIndex;
  const QVector<int> &segPrev = boundariesVertices.at( ( minYSgementIndex + segCount - 1 ) % segCount ).verticesIndex;
  const QVector<int> &segNext = boundariesVertices.at( ( minYSgementIndex + 1 ) % segCount ).verticesIndex;
  if ( seg.isEmpty() || segPrev.isEmpty() || segNext.isEmpty() )
    return;

  const QPointF vert = mesh->vertexPosition( seg.first() );
  const QPointF vertPrev = mesh->vertexPosition( segPrev.first() );
  const QPointF vertNext = mesh->vertexPosition( segNext.first() );

  const QPointF vectPrev = vertPrev - vert;
  const QPointF vectNext = vertNext - vert;

  double crossProduct = vectPrev.x() * vectNext.y() - vectNext.x() * vectPrev.y();

  bool prevIsDefined = false;
  mTelemacBoundaryVertex.clear();
  QList<ReosHydraulicStructureBoundaryCondition *> ret;
  QMap<int, int> verticesToTelemacIndex;
  for ( int i = 0; i < segCount; ++i )
  {
    int segIndex = ( startSegmentIndex + i ) % segCount;
    const QVector<int> &curSeg = boundariesVertices.at( segIndex ).verticesIndex;
    int vertCount = curSeg.count();
    ReosHydraulicStructureBoundaryCondition *curBc = boundariesVertices.at( i ).boundaryCondition;
    if ( curBc && ( ret.isEmpty() || curBc != ret.last() ) )
      ret.append( curBc );

    for ( int j = 0; j < vertCount; ++j )
    {
      int vertIndex = curSeg.at( j );
      TelemacBoundaryLine bound;
      if ( prevIsDefined )
      {
        bound = mTelemacBoundaryVertex.last();
        prevIsDefined = false;
      }
      else if ( curBc )
      {
        switch ( curBc->conditionType() )
        {
          case ReosHydraulicStructureBoundaryCondition::Type::InputFlow:
            bound.LIHBOR = 4;
            bound.LIUBOR = 5;
            bound.LIVBOR = 5;
            bound.LITBOR = 4;
            break;
          case ReosHydraulicStructureBoundaryCondition::Type::OutputLevel:
            bound.LIHBOR = 5;
            bound.LIUBOR = 4;
            bound.LIVBOR = 4;
            bound.LITBOR = 4;
            break;
          case ReosHydraulicStructureBoundaryCondition::Type::NotDefined:
          case ReosHydraulicStructureBoundaryCondition::Type::DefinedExternally:
            break;
        }
      }
      bound.vertIndex = vertIndex + 1;
      mTelemacBoundaryVertex.append( bound );
      verticesToTelemacIndex[vertIndex] = mTelemacBoundaryVertex.count() - 1;
    }
    prevIsDefined = curBc != nullptr;
  }

  if ( prevIsDefined ) //need to set the first point as a boundary
  {
    int vertexIndex = mTelemacBoundaryVertex.first().vertIndex;
    mTelemacBoundaryVertex.first() = mTelemacBoundaryVertex.last();
    mTelemacBoundaryVertex.first().vertIndex = vertexIndex;
  }

  QList<int> allVertices;
  for ( const TelemacBoundaryLine &bound : std::as_const( mTelemacBoundaryVertex ) )
    allVertices.append( bound.vertIndex - 1 );

  QList<int> exteriorVerticesIndex;
  QList<QList<int>> holesVerticesIndex;
  resolveExteriorAndHoles( mesh, allVertices, mTelemacBoundaryVertex, exteriorVerticesIndex, holesVerticesIndex );

  populateEnvelopFromTelemacBoundaryVertex( mesh,
                                            mTelemacBoundaryVertex,
                                            exteriorVerticesIndex,
                                            holesVerticesIndex,
                                            verticesToTelemacIndex,
                                            mBoundarySegmentVertices,
                                            mHoleSegmentVertices,
                                            mBoundaryConditionTypes,
                                            mLiquidDomainSegmentIndex,
                                            mEnvelop,
                                            mHoles );
}

int ReosTelemacBoundaries::boundaryVertexCount() const
{
  return mTelemacBoundaryVertex.count();
}

QList<int> ReosTelemacBoundaries::boundaryVertexIndexes() const
{
  QList<int> ret;

  for ( const TelemacBoundaryLine &bound : mTelemacBoundaryVertex )
    ret.append( bound.vertIndex - 1 );

  return ret;
}

QPolygonF ReosTelemacBoundaries::envelop() const
{
  return mEnvelop;
}

QList<QPolygonF> ReosTelemacBoundaries::holes() const
{
  return mHoles;
}

QList<ReosHydraulicStructureBoundaryCondition::Type> ReosTelemacBoundaries::boundaryConditionTypes() const
{
  return mBoundaryConditionTypes;
}

QList<QList<int> > ReosTelemacBoundaries::liquidDomainSegmentIndex() const
{
  QList<QList<int>> ret;
  for ( const QSet<int> &set : mLiquidDomainSegmentIndex )
    ret.append( set.values() );

  std::sort( ret.begin(), ret.end() );
  return ret;
}

QVector<QVector<int> > ReosTelemacBoundaries::boundarySegmentVertices() const
{
  return mBoundarySegmentVertices;
}

QVector<QVector<QVector<int> > > ReosTelemacBoundaries::holeSegmentVertices() const
{
  return mHoleSegmentVertices;
}

QList<ReosTelemacBoundaries::TelemacBoundaryLine> ReosTelemacBoundaries::populateTelemacBoundaryVertexFromFile( const QString &boundaryFilePath, QMap<int, int> &verticesToTelemacIndex )
{
  QList<TelemacBoundaryLine> telemacBoundaryVertex;
  QFile file( boundaryFilePath );
  if ( !file.open( QIODevice::ReadOnly | QIODevice::Text ) )
    return telemacBoundaryVertex;

  QTextStream stream( &file );

  // LIHBOR LIUBOR LIVBOR X.XXX X.XXX X.XXX X.XXX bound.LITBOR X.XXX X.XXX X.XXX vertIndex position in file;
  // example line : 2 2 2  0.000 0.000 0.000 0.000  2  0.000 0.000 0.000          32           2
  while ( !stream.atEnd() )
  {
    const QString line = stream.readLine().trimmed();
    QStringList parts = line.split( QRegularExpression( "\\s+" ), Qt::SkipEmptyParts );
    int a = 1;
    TelemacBoundaryLine boundary;
    boundary.LIHBOR = parts.at( 0 ).toInt();
    boundary.LIUBOR = parts.at( 1 ).toInt();
    boundary.LIVBOR = parts.at( 2 ).toInt();
    boundary.LITBOR = parts.at( 7 ).toInt();
    boundary.vertIndex = parts.at( 11 ).toInt();

    telemacBoundaryVertex.append( boundary );
  }
  verticesToTelemacIndex.clear();

  for ( qsizetype i = 0; i < telemacBoundaryVertex.size(); ++i )
    verticesToTelemacIndex[telemacBoundaryVertex[i].vertIndex - 1] = i;

  return telemacBoundaryVertex;
}


static void buildVerticesRing(
  ReosMesh *mesh,
  const QList<ReosTelemacBoundaries::TelemacBoundaryLine> &telemacVertices,
  const QList<int> ringVertices,
  const QMap<int, int> &verticesToTelemacIndex,
  QVector<QVector<int>> &boundarySegmentVertices,
  QList<ReosHydraulicStructureBoundaryCondition::Type> &boundaryConditionTypes,
  QList<QSet<int> > &liquidDomainSegmentIndex,
  QPolygonF &ring )
{
  constexpr double epsilon = 1e-5;
  QVector<QPointF> simplified;
  int ringVertexCount = ringVertices.count();
  int onLiquidBound = false;

  boundarySegmentVertices.clear();
  boundarySegmentVertices.append( QVector<int>() );

  for ( int i = 0; i < ringVertexCount; ++i )
  {
    int ringVert = ringVertices.at( i );
    const ReosTelemacBoundaries::TelemacBoundaryLine &bound1 = telemacVertices.at( verticesToTelemacIndex.value( ringVertices.at( i ) ) );
    const ReosTelemacBoundaries::TelemacBoundaryLine &bound2 = telemacVertices.at( verticesToTelemacIndex.value( ringVertices.at( ( i + 1 ) % ringVertexCount ) ) );
    const ReosTelemacBoundaries::TelemacBoundaryLine &bound3 = telemacVertices.at( verticesToTelemacIndex.value( ringVertices.at( ( i + 2 ) % ringVertexCount ) ) );

    boundarySegmentVertices.last().append( bound1.vertIndex - 1 );

    const QPointF &p1 = mesh->vertexPosition( bound1.vertIndex - 1 );
    const QPointF &p2 = mesh->vertexPosition( bound2.vertIndex - 1 );
    const QPointF &p3 = mesh->vertexPosition( bound3.vertIndex - 1 );

    const double v1x = p2.x() - p1.x();
    const double v1y = p2.y() - p1.y();
    const double v2x = p3.x() - p2.x();
    const double v2y = p3.y() - p2.y();
    const double len1Squared = v1x * v1x + v1y * v1y;
    const double len2Squared = v2x * v2x + v2y * v2y;
    bool collinear = false;
    // Handle duplicated consecutive points.
    if ( qFuzzyIsNull( len1Squared ) || qFuzzyIsNull( len2Squared ) )
    {
      collinear = true;
    }
    else
    {
      const double cross = v1x * v2y - v1y * v2x;
      const double crossSquared = cross * cross;
      const double toleranceSquared = epsilon * epsilon * len1Squared * len2Squared;
      collinear = crossSquared <= toleranceSquared;
    }

    bool startLiquid = !( bound2.isSolidBoundary() || bound2.isSameBoundary( bound1 ) );
    bool endLiquid = !( bound2.isSolidBoundary() || bound2.isSameBoundary( bound3 ) );

    if ( startLiquid )
    {
      onLiquidBound = true;
      boundaryConditionTypes.append( bound2.boundaryConditionType() );
      liquidDomainSegmentIndex.append( QSet<int>() );
    }

    if ( !collinear || startLiquid || endLiquid )
    {
      // p2 is not collinear, therefore keep it.
      simplified.append( p2 );
      boundarySegmentVertices.append( QVector<int>() );

      if ( onLiquidBound && !startLiquid )
        liquidDomainSegmentIndex[boundaryConditionTypes.count() - 1].insert( simplified.count() - 1 );
    }

    if ( endLiquid )
      onLiquidBound = false;
  }

  if ( boundarySegmentVertices.last().isEmpty() )
    boundarySegmentVertices.removeLast();

  ring = simplified;
  // we the algorithm, the resulting polygon got it first vertex at the end
  ring.prepend( ring.last() );
  ring.pop_back();

  Q_ASSERT( liquidDomainSegmentIndex.count() == boundaryConditionTypes.count() );
  Q_ASSERT( boundarySegmentVertices.count() == ring.count() );
}

void ReosTelemacBoundaries::populateEnvelopFromTelemacBoundaryVertex(
  ReosMesh *mesh,
  const QList<TelemacBoundaryLine> &telemacVertices,
  const QList<int> &exteriorVertices,
  const QList<QList<int> > &holesVertices,
  const QMap<int, int> &verticesToTelemacIndex,
  QVector<QVector<int>> &boundarySegmentVertices,
  QVector<QVector<QVector<int> > > &holesSegmentVertices,
  QList<ReosHydraulicStructureBoundaryCondition::Type> &boundaryConditionTypes,
  QList<QSet<int> > &liquidDomainSegmentIndex,
  QPolygonF &envelop,
  QList<QPolygonF> &holesEvelops )
{
  if ( telemacVertices.isEmpty() || !mesh )
    return;

  boundaryConditionTypes.clear();
  liquidDomainSegmentIndex.clear();

  //Starting with exterior ring
  buildVerticesRing( mesh, telemacVertices, exteriorVertices, verticesToTelemacIndex, boundarySegmentVertices, boundaryConditionTypes, liquidDomainSegmentIndex, envelop );

  //Then holes
  holesEvelops.clear();
  holesSegmentVertices.clear();
  for ( const QVector<int> &holeVertices : holesVertices )
  {
    QVector<QVector<int>> holeBoundarySegmentVertices;
    QList<ReosHydraulicStructureBoundaryCondition::Type> holeBoundaryConditionTypes;
    QList<QSet<int>> holeLiquidDomainSegmentIndex;
    QPolygonF holeEnvelop;

    buildVerticesRing( mesh, telemacVertices, holeVertices, verticesToTelemacIndex, holeBoundarySegmentVertices, holeBoundaryConditionTypes, holeLiquidDomainSegmentIndex, holeEnvelop );
    if ( holeEnvelop.last() != holeEnvelop.first() )
      holeEnvelop.append( holeEnvelop.first() );
    holesEvelops.append( holeEnvelop );

    holesSegmentVertices.append( holeBoundarySegmentVertices );
    boundaryConditionTypes.append( holeBoundaryConditionTypes );
    liquidDomainSegmentIndex.append( holeLiquidDomainSegmentIndex );
  }

  Q_ASSERT( liquidDomainSegmentIndex.count() == boundaryConditionTypes.count() );
  Q_ASSERT( boundarySegmentVertices.count() == envelop.count() );
}

ReosTelemacLiquidBoundaries::ReosTelemacLiquidBoundaries( const QString &liquidBoudaryFilePath )
  : mLiquidBoundaryFilePath( liquidBoudaryFilePath )
{}

void ReosTelemacLiquidBoundaries::parse() const
{
  QFile file( mLiquidBoundaryFilePath );
  if ( !file.open( QIODevice::ReadOnly | QIODevice::Text ) )
    return;

  QTextStream stream( &file );

  while ( !stream.atEnd() )
  {
    const QString line = stream.readLine().trimmed();
    if ( line.startsWith( "#" ) || line.isEmpty() )
      continue;

    QStringList parts = line.split( QRegularExpression( "\\s+" ), Qt::SkipEmptyParts );
    if ( parts.count() < 2 )
      continue;

    if ( parts.at( 0 ) == 'T' )
    {
      QStringList seriesHeader = parts.mid( 1 );
      const QString unitline = stream.readLine();
      QStringList units = unitline.split( QRegularExpression( "\\s+" ), Qt::SkipEmptyParts );

      for ( int i = 0; i < seriesHeader.count(); ++i )
      {
        TelemacLiquidBoundary bc;
        bc.header = seriesHeader.at( i );
        bc.unit = units.value( i + 1, QString() );
        bc.rank = bc.header.mid( bc.header.indexOf( '(' ) + 1, bc.header.indexOf( ')' ) - bc.header.indexOf( '(' ) - 1 ).toInt();
        if ( bc.header.startsWith( "Q(" ) )
          bc.type = ReosHydraulicStructureBoundaryCondition::Type::InputFlow;
        else if ( bc.header.startsWith( "SL(" ) )
          bc.type = ReosHydraulicStructureBoundaryCondition::Type::OutputLevel;
        else
          bc.type = ReosHydraulicStructureBoundaryCondition::Type::NotDefined;

        mSeries.append( bc );
      }

      while ( !stream.atEnd() )
      {
        const QString valueLine = stream.readLine().trimmed();
        const QStringList valueParts = valueLine.split( QRegularExpression( "\\s+" ), Qt::SkipEmptyParts );
        Q_ASSERT( valueParts.count() == seriesHeader.count() + 1 );
        bool ok = false;
        double time = valueParts.at( 0 ).toDouble( &ok );
        if ( !ok )
          continue;
        for ( int i = 1; i < valueParts.count(); ++i )
        {
          const QString &valueStr = valueParts.at( i );
          {
            bool ok;
            double value = valueStr.toDouble( &ok );
            if ( !ok )
              continue;
            mSeries[i - 1].time.append( time );
            mSeries[i - 1].value.append( value );
          }
        }
      }
    }
  }
}

ReosTelemacLiquidBoundaries::TelemacLiquidBoundary *ReosTelemacLiquidBoundaries::boundaryCondition( int rank, ReosHydraulicStructureBoundaryCondition::Type type ) const
{
  if ( mSeries.isEmpty() )
    parse();

  if ( mSeries.isEmpty() )
    return nullptr;

  for ( TelemacLiquidBoundary &bc : mSeries )
  {
    if ( bc.rank == rank && bc.type == type )
      return &bc;
  }

  return nullptr;
}

void ReosTelemacBoundaries::resolveExteriorAndHoles(
  ReosMesh *mesh,
  const QList<int> &allVertices,
  QList<TelemacBoundaryLine> &telemacBoundary,
  QList<int> &exteriorVertices,
  QList<QList<int> > &holesVertices )
{
  // here we should reconstruct the bondary AND the holes to fill ReosMeshFrameData
  QList<QSet<int>> verticesToFaces;
  verticesToFaces.fill( QSet<int>(), mesh->vertexCount() );
  QList<QSet<int>> facesToVertices;
  facesToVertices.fill( QSet<int>(), mesh->faceCount() );

  const QVector<QVector<int>> &faces = mesh->faces();
  for ( qsizetype f = 0; f < faces.count(); ++f )
  {
    const QVector<int> &face = faces.at( f );
    for ( qsizetype v = 0; v < face.count(); ++v )
    {
      int vertexIndex = face.at( v );
      if ( vertexIndex >= 0 && vertexIndex < verticesToFaces.count() )
      {
        verticesToFaces[vertexIndex].insert( f );
        facesToVertices[f].insert( vertexIndex );
      }
    }
  }

  QList<int> allBoundaryVertices = allVertices;

  holesVertices.clear();
  exteriorVertices.clear();

  if ( allBoundaryVertices.isEmpty() )
    return;

  int first = allBoundaryVertices.first();
  int prev = first;
  int telemacIndex = 0;
  allBoundaryVertices.pop_front();
  telemacIndex++;

  bool exteriorFound = false;
  exteriorVertices.append( first );
  int currentVertex = allBoundaryVertices.first();
  int prevFace = -1;


  while ( !allBoundaryVertices.empty() )
  {
    allBoundaryVertices.pop_front();
    telemacIndex++;
    const QSet<int> &relatedFaces = verticesToFaces.at( prev );
    for ( int f : relatedFaces )
    {
      if ( facesToVertices.at( f ).contains( currentVertex ) )
      {
        prev = currentVertex;
        if ( !exteriorFound )
          exteriorVertices.append( currentVertex );
        else
          holesVertices.last().append( currentVertex );

        if ( !allBoundaryVertices.empty() )
          currentVertex = allBoundaryVertices.first();
        prevFace = f;
        break;
      }
      else if ( facesToVertices.at( f ).contains( first ) && f != prevFace && prevFace != -1 )
      {
        exteriorFound = true;
        holesVertices.append( QList<int>( { currentVertex } ) );
        first = currentVertex;
        prevFace = -1;
        prev = currentVertex;
        if ( !allBoundaryVertices.empty() )
          currentVertex = allBoundaryVertices.first();
        break;
      }
    }
  }

  for ( int i = holesVertices.count() - 1; i >= 0; --i )
  {
    if ( holesVertices.at( i ).isEmpty() )
      holesVertices.removeAt( i );
  }
}

bool ReosTelemacBoundaries::saveToFile( const QString &boudaryFilePath ) const
{
  QFile file( boudaryFilePath );

  if ( !file.open( QIODevice::WriteOnly ) )
    return false;

  QTextStream stream( &file );
  const QString templateLine = QStringLiteral( "%1 %2 %3 0.0 0.0 0.0 0.0 %4 0.0 0.0 0.0 %5 %6\n" );
  for ( qsizetype i = 0; i < mTelemacBoundaryVertex.count(); ++i )
  {
    const TelemacBoundaryLine &bound = mTelemacBoundaryVertex.at( i );
    stream << templateLine
                .arg( QString::number( bound.LIHBOR ), QString::number( bound.LIUBOR ), QString::number( bound.LIVBOR ), QString::number( bound.LITBOR ), QString::number( bound.vertIndex ), QString::number( i + 1 ) );
  }

  return true;
}

QVector<int> ReosTelemacBoundaries::ipobo( ReosMesh *mesh )
{
  QVector<int> ret;
  ret.fill( 0, mesh->vertexCount() );

  for ( qsizetype i = 0; i < mTelemacBoundaryVertex.count(); ++i )
  {
    const TelemacBoundaryLine &bound = mTelemacBoundaryVertex.at( i );
    ret[bound.vertIndex - 1] = i + 1;
  }

  return ret;
}
