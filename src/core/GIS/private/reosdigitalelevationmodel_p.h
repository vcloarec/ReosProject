/***************************************************************************
                      reosdigitalelevationmodel.h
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

#ifndef REOSDIGITALELEVATIONMODEL_P_H
#define REOSDIGITALELEVATIONMODEL_P_H

#define SIP_NO_FILE

#include <math.h>
#include <qgsrasterlayer.h>
#include <qgsmeshlayer.h>
#include <qgscoordinatetransformcontext.h>
#include <qgscoordinatetransform.h>
#include <qgstriangularmesh.h>

#include "reosdigitalelevationmodel.h"

class ReosDigitalElevationModel_p
{
  public:
    ReosDigitalElevationModel_p( const QgsCoordinateTransformContext &transformContext );
    virtual ~ReosDigitalElevationModel_p();

    QgsCoordinateTransformContext transformContext() const;
    QgsCoordinateTransform transformToDem( const QgsCoordinateReferenceSystem &sourceCrs ) const;

    virtual QgsCoordinateReferenceSystem qgsCrs() const = 0;
    virtual double elevationAt( const QgsPointXY &point, const QgsCoordinateTransform &transformToDem ) const = 0;

  private:
    QgsCoordinateTransformContext mTransformContext;
};

class ReosDigitalElevationModelRaster_p : public ReosDigitalElevationModelRaster, public ReosDigitalElevationModel_p
{
  public:
    ReosDigitalElevationModelRaster_p( QgsRasterLayer *rasterLayer, const QgsCoordinateTransformContext &transformContext );
    ReosDigitalElevationModelRaster_p( const QString &uri, const QgsCoordinateTransformContext &transformContext );

    //! Implementation details that can be used directly in the core scope
    double elevationAt( const QgsPointXY &point, const QgsCoordinateTransform &transformToDem ) const override;

    double elevationAt( const QPointF &point, const QString &pointCrs = QString() ) const override;
    QgsCoordinateReferenceSystem qgsCrs() const override;

    QPolygonF elevationOnPolyline( const QPolygonF &polyline, const QString &polylineCrs = QString(), ReosProcess *process = nullptr ) const override;
    double averageElevationInPolygon( const QPolygonF &polygon, const QString &polygonCrs, ReosProcess *process ) const override;
    double averageElevationOnGrid( const ReosRasterMemory<unsigned char> &grid, const ReosRasterExtent &gridExtent, ReosProcess *process = nullptr ) const override;
    QList<QList<float>> classifyElevationOnGrid( const ReosRasterMemory<unsigned char> &grid, const ReosRasterExtent &gridExtent, ReosProcess *process = nullptr ) const override;
    ReosRasterMemory<float> extractMemoryRasterSimplePrecision(
      const ReosMapExtent &destinationExtent, ReosRasterExtent &outputRasterExtent, float &maxValue, const QString &destinationCrs = QString(), ReosProcess *process = nullptr
    ) const override;
    ReosRasterMemory<float> extractMemoryRasterSimplePrecision( const ReosRasterExtent &destinationRasterExtent, ReosProcess *process = nullptr ) const override;
    QString source() const override;
    double noDataValue() const override;
    QString crs() const override;

  private:
    std::unique_ptr<QgsRasterDataProvider> mDataProvider;
    QgsCoordinateReferenceSystem mCrs;
    QString mSourceId;
    ReosRasterExtent mExtent;

    //! Adjust the extent to the border of pixel of the raster (extent increase)
    ReosRasterExtent rasterExtent( const QgsRectangle &originalExtent ) const;
};


class ReosDigitalElevationModelMesh_p : public ReosDigitalElevationModel, public ReosDigitalElevationModel_p
{
  public:
    ReosDigitalElevationModelMesh_p( QgsMeshLayer *meshlayer, const QString &groupZvalue, const QgsCoordinateTransformContext &transformContext );

    virtual QgsCoordinateReferenceSystem qgsCrs() const;
    virtual double elevationAt( const QgsPointXY &point, const QgsCoordinateTransform &transformToDem ) const;
    double elevationAt( const QPointF &point, const QString &pointCrs = QString() ) const;

  private:
    std::unique_ptr<QgsMeshDataProvider> mDataProvider;
    QString mZDataset;
    QgsMeshDatasetIndex mDatasetIndex;
    QgsTriangularMesh mTriangularMesh;
};


class ReosDigitalElevationModelFactory
{
  public:
    static ReosDigitalElevationModelRaster *createDEM( QgsRasterLayer *rasterLayer, const QgsCoordinateTransformContext &transformContext )
    {
      return new ReosDigitalElevationModelRaster_p( rasterLayer, transformContext );
    }

    static ReosDigitalElevationModel *createDEMFromMesh( QgsMeshLayer *meshLayer, const QString &zElevationGroup, const QgsCoordinateTransformContext &transformContext )
    {
      return new ReosDigitalElevationModelMesh_p( meshLayer, zElevationGroup, transformContext );
    }

    static ReosDigitalElevationModelRaster *createDEMFromUri( const QString &uri, const QgsCoordinateTransformContext &transformContext )
    {
      return new ReosDigitalElevationModelRaster_p( uri, transformContext );
    }
};

#endif // REOSDIGITALELEVATIONMODEL_P_H
