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

#ifndef REOSTELEMACBOUNDARIES_H
#define REOSTELEMACBOUNDARIES_H

#include <QPolygonF>
#include "reoshydraulicstructureboundarycondition.h"
#include "reostimeseries.h"
#include "reosmesh.h"


class ReosTelemacBoundaries
{
  public:
    struct TelemacBoundaryLine
    {
        int LIHBOR = 2;
        int LIUBOR = 2;
        int LIVBOR = 2;

        int LITBOR = 2;

        int vertIndex = -1;

        bool isSolidBoundary() const { return LIHBOR == 2 && LIUBOR == 2 && LIVBOR == 2; }
        bool isSameBoundary( const TelemacBoundaryLine &other ) const { return LIHBOR == other.LIHBOR && LIUBOR == other.LIUBOR && LIVBOR == other.LIVBOR && LITBOR == other.LITBOR; }

        ReosHydraulicStructureBoundaryCondition::Type boundaryConditionType() const
        {
          if ( LIHBOR == 4 && LIUBOR == 5 && LIVBOR == 5 )
            return ReosHydraulicStructureBoundaryCondition::Type::InputFlow;
          else if ( LIHBOR == 5 && LIUBOR == 4 && LIVBOR == 4 )
            return ReosHydraulicStructureBoundaryCondition::Type::OutputLevel;
          else
            return ReosHydraulicStructureBoundaryCondition::Type::NotDefined;
        }
    };

    ReosTelemacBoundaries() = default;
    ReosTelemacBoundaries( ReosMesh *mesh, const QString &boudaryFilePath );
    ReosTelemacBoundaries( ReosMesh *mesh, QVector<ReosBoundaryConditionVertices> boundariesVertices );

    bool saveToFile( const QString &boudaryFilePath ) const;

    static void createBoundaries( ReosMesh *mesh, const QString &boudaryFilePath, const QVector< QVector<int>> boundariesVertices, const QList<ReosHydraulicStructureBoundaryCondition *> &reosBoundary );

    bool isValid() const { return !mEnvelop.isEmpty(); }
    //! One-based CLI row of the first isolated vertex, or zero if none was found.
    int isolatedVertexRow() const { return mIsolatedVertexRow; }

    int boundaryVertexCount() const;
    QList<int> boundaryVertexIndexes() const;
    QPolygonF envelop() const;
    QList<QPolygonF> holes() const;

    QList<ReosHydraulicStructureBoundaryCondition::Type> boundaryConditionTypes() const;
    QList<QList<int> > liquidDomainSegmentIndex() const;

    QVector<QVector<int>> boundarySegmentVertices() const;
    QVector<QVector<QVector<int>>> holeSegmentVertices() const;

    QVector<int> ipobo( ReosMesh *mesh );

  private:
    int mIsolatedVertexRow = 0;
    void initialize( ReosMesh *mesh, const QMap<int, int> &verticesToTelemacIndex );

    QString mBoundaryFilePath;
    QPolygonF mEnvelop;
    QList<QPolygonF> mHoles;
    QList<TelemacBoundaryLine> mTelemacBoundaryVertex;
    QList<ReosHydraulicStructureBoundaryCondition::Type> mBoundaryConditionTypes;
    QList<QList<int>> mLiquidDomainSegmentIndex;
    QVector<QVector<int>> mBoundarySegmentVertices;
    QVector<QVector<QVector<int>>> mHoleSegmentVertices;

    static QList<TelemacBoundaryLine> populateTelemacBoundaryVertexFromFile( const QString &boundaryFilePath, QMap<int, int> &verticesToTelemacIndex );
    static void resolveExteriorAndHoles( ReosMesh *mesh, const QList<int> &allVertices, QList<TelemacBoundaryLine> &telemacBoundary, QList<int> &exteriorVertices, QList<QList<int> > &holesVertices );
    static void populateEnvelopFromTelemacBoundaryVertex(
      ReosMesh *mesh,
      const QList<TelemacBoundaryLine> &telemacVertices,
      const QList<int> &exteriorVertices,
      const QList<QList<int> > &holesVertices,
      const QMap<int, int> &verticesToTelemacIndex,
      QVector<QVector<int>> &boundarySegmentVertices,
      QVector<QVector<QVector<int>>> &holesSegmentVertices,
      QList<ReosHydraulicStructureBoundaryCondition::Type> &boundaryConditionTypes,
      QList<QList<int> > &liquidDomainSegmentIndex,
      QPolygonF &envelop,
      QList<QPolygonF> &holesEvelops );
};


class ReosTelemacLiquidBoundaries
{
  public:
    struct TelemacLiquidBoundary
    {
        int rank = -1;
        QString header;
        QString unit;
        QList<double> time;
        QList<double> value;
        ReosHydraulicStructureBoundaryCondition::Type type;
    };

    ReosTelemacLiquidBoundaries() = default;
    ReosTelemacLiquidBoundaries( const QString &liquidBoudaryFilePath );

    TelemacLiquidBoundary *boundaryCondition( int rank, ReosHydraulicStructureBoundaryCondition::Type type ) const;

  private:
    QString mLiquidBoundaryFilePath;
    mutable QList<TelemacLiquidBoundary> mSeries;

    void parse() const;
};

#endif // REOSTELEMACBOUNDARIES_H
