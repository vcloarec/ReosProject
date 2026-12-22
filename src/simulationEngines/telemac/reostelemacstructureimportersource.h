/***************************************************************************
  reostelemacstructureimportersource.h - ReosTelemacStructureImporterSource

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

#ifndef REOSTELEMACSTRUCTUREIMPORTERSOURCE_H
#define REOSTELEMACSTRUCTUREIMPORTERSOURCE_H

#include "reosstructureimporter.h"
#include "reostelemacsteeringfile.h"
#include "reostelemacboundaries.h"

class ReosHydraulicNetwork;

class ReosTelemacStructureImporterSource : public ReosStructureImporterSource
{
  public:
    ReosTelemacStructureImporterSource( const QString &steeringFile, const ReosHydraulicNetworkContext &context );
    virtual ~ReosTelemacStructureImporterSource() = default;

    virtual ReosStructureImporterSource *clone() const override;
    virtual ReosStructureImporter *createImporter() const override;
    virtual ReosStructureSourceWritter *createWritter() const override;
    virtual ReosEncodedElement encode( const ReosHydraulicNetworkContext &context ) const override;

    void setReferenceTime( const QDateTime &referenceTime );
    const QDateTime &referenceTime() const { return mReferenceTime; };

  private:
    QString mSteeringFilePath;
    ReosHydraulicNetwork *mNetwork = nullptr;
    QDateTime mReferenceTime;
};


class ReosTelemacStructureImporter : public ReosStructureImporter
{
  public:
    ReosTelemacStructureImporter( const QString &steeringFile, const ReosHydraulicNetworkContext &context, const ReosTelemacStructureImporterSource *source );
    ~ReosTelemacStructureImporter() = default;

    QString importerKey() const override { return ReosTelemac2DSimulation::staticKey(); };

    ReosHydraulicStructure2D::Structure2DCapabilities capabilities() const override;

    QString crs() const override;

    QPolygonF domain() const override;
    QList<QPolygonF> holes() const override;
    QVector<QVector<int>> boundarySegmentVertices() const override;

    QVector<QVector<QVector<int>>> holeSegmentVertices() const override;

    //! Creates and returns a mesh
    ReosMesh *mesh( const QString &destinationCrs ) const override;

    //! Creates and returnd a mesh for a specific \a scheme associated to a \a structure
    ReosMesh *mesh( ReosHydraulicStructure2D *structure, ReosHydraulicScheme *scheme, const QString &destinationCrs ) const override { return nullptr; }

    QList<ReosHydraulicStructureBoundaryCondition *> createBoundaryConditions( ReosHydraulicStructure2D *structure, const ReosHydraulicNetworkContext &context ) const override;
    QList<ReosHydraulicSimulation *> createSimulations( ReosHydraulicStructure2D *parent ) const override;

    //! Updates the boundary condition, remove not exising add new ones
    void updateBoundaryConditions( const QSet<QString> &currentBoundaryId, ReosHydraulicStructure2D *structure, const ReosHydraulicNetworkContext &context ) const override {};

    bool isValid() const override;

    const ReosStructureImporterSource *source() const override { return mSource; };

  private:
    QDir mDirectory;
    ReosTelemacSteeringFile mSteeringFile;
    mutable std::unique_ptr<ReosMesh> mGeometryMesh;
    mutable ReosTelemacBoundaries mBoundaries;
    const ReosTelemacStructureImporterSource *mSource = nullptr;
    mutable ReosMeshFrameData mMeshData;

    void loadGeometry() const;
};

class ReosTelemacSourceWritter : public ReosStructureSourceWritter
{
  public:
    ReosTelemacSourceWritter( const QString mSteeringFilePath, const ReosHydraulicNetworkContext &context );
    virtual ~ReosTelemacSourceWritter() = default;

    bool writeGeometry( const QVector<QVector<int>> &boundaryVertices,
                        const QVector<QVector<QVector<int>>> &holesVertices,
                        const QVector<ReosBoundaryConditionVertices> &boundariesConditionsVertices,
                        ReosMesh *mesh ) override;

  private:
    ReosTelemacSteeringFile mSteeringFile;
};


#endif // REOSTELEMACSTRUCTUREIMPORTERSOURCE_H
