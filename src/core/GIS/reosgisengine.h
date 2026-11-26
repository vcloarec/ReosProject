/***************************************************************************
                      reosgisengine.h
                     --------------------------------------
Date                 : 17-09-2020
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
#ifndef REOSGISENGINE_H
#define REOSGISENGINE_H


#include <cmath>
#include <QAbstractItemModel>

#include "reoscore.h"
#include "reosmemoryraster.h"
#include "reosmodule.h"
#include "reosencodedelement.h"
#include "reosarea.h"
#include "reosduration.h"

class ReosDigitalElevationModel;
class ReosDigitalElevationModelRaster;
class ReosDigitalElevationModelProvider;
class QgsRasterLayer;
class ReosMapExtent;
class ReosSpatialPosition;
class ReosRasterExtent;
class ReosCoordinateSystemTransformer_impl;


#ifndef SIP_RUN

/**
 * Class that is able to transform coordinates from other thread than the main thread.
 * Singleton ReosGisEngine live in the main thread and could not be allowed to be used in other thread.
 * Calling of ReosGisEngine::getCoordinateTransformer() creates a new instance of ReosCoordinateSystemTransformer
 * that can be used from another thread.
 * Default constructor of this class create a instance that can't be used ti transform coordinates (does nothing).
 */
class REOSCORE_EXPORT ReosCoordinateSystemTransformer
{
  public:
    ReosCoordinateSystemTransformer();
    ReosCoordinateSystemTransformer( const ReosCoordinateSystemTransformer &other );
    ReosCoordinateSystemTransformer &operator=( const ReosCoordinateSystemTransformer &rhs );
    ~ReosCoordinateSystemTransformer();

    QPolygonF transformToCoordinates( const QString &sourceCRS, const QPolygonF &sourcePolygon, const QString &destinationCrs ) const;

  private:
    std::unique_ptr<ReosCoordinateSystemTransformer_impl> d;

    friend class ReosGisEngine;
};

#endif // #ifndef SIP_RUN

/**
 * Handles GIS layers.
 */
class REOSCORE_EXPORT ReosGisEngine : public ReosModule
{
    Q_OBJECT
  public:
    //! Supported layer types
    enum LayerType
    {
      NoLayer,
      VectorLayer,
      RasterLayer,
      MeshLayer,
      NotSupported
    };

    //! Constructor
    ReosGisEngine( QObject *parent = nullptr );
    ~ReosGisEngine();

    static QString staticName() { return QStringLiteral( "gis-engine" ); }

    void initGisEngine();

    //! Adds a vector layer, if the loaded vector layer is invalid, do nothing and return false
    QString addVectorLayer( const QString &uri, const QString &name = QString() );

    /**
     *  Adds a raster layer, if the loaded vector layer is invalid, do nothing and return false.
     *  If the raster layer as to be registered as a DEM, \a isDem has to point to a bool with true value.
     */
    QString addRasterLayer( const QString &uri, const QString &name = QString(), bool *isDEM SIP_PYARGREMOVE = nullptr );

    /**
     *  Adds a dem raster layer, if the loaded vector layer is invalid, do nothing and return false.
     */
    QString addDemRasterLayer( const QString &uri, const QString &name = QString() );

    //! Adds a raster layer, if the loaded vector layer is invalid, do nothing and return false
    QString addMeshLayer( const QString &uri, const QString &name = QString() );

    //! Returns the layer type corresponding to the the layer Id
    LayerType layerType( const QString &layerId ) const;

    //! Returns the name of the layer with \a layerId
    QString layerName( const QString &layerId ) const;

    //! Returns whether the layer exists and is valid
    bool hasValidLayer( const QString &layerId ) const;

    //! Returns the extent of the layer with \a layerId. If the layer does not exist or is invalid, returns an invalid extent
    ReosMapExtent layerExtent( const QString &layerId ) const;

    //! Returns the raster extent of the layer with \a layerId. If the layer does not exist or is invalid, returns an invalid raster extent
    ReosRasterExtent layerRasterExtent( const QString &layerId ) const;

    //! Returns the count of layers in the project
    int layersCount() const;

    //! Returns the model containing GIS layers tree
    QAbstractItemModel *layerTreeModel() SIP_SKIP;

    //! Returns vector layer file suffix filter
    QString vectorLayerFilters() const;
    //! Returns raster layer file suffix filter
    QString rasterLayerFilters() const;
    //! Returns mesh layer file suffix filter
    QString meshLayerFilters() const;

    //! Returns the coordinate reference system of the GIS project
    QString crs() const;

    //! Returns a WKT string of the CRS defined by the EPSG code \a epsgCode
    static QString crsFromEPSG( int epsgCode );

    //! Returns a WKT string of the CRS defined by a Proj string \a epsgCode
    static QString crsFromProj( const QString &projtring );

    //! Return the WKT1 string of the crs defined by watherver WKT string \a crs
    static QString crsWkt1( const QString &crs );

    //! Return the ESRI WKT string of the crs defined by watherver WKT string \a crs
    static QString crsEsriWkt( const QString &crs );

    //! Sets the coordinate reference system of the GIS project
    void setCrs( const QString &crsString );

    //! Returns wheter the crs is recognized and valid
    static bool crsIsValid( const QString &crs );

    static QString projStringToWkt( const QString &projString );

    //! loads a QGIS project as GIS project
    void loadQGISProject( const QString &fileName );

    //! Saves the GIS project as a QGIS project
    void saveQGISProject( const QString &fileName ) const;

    //! Registers the layer with \a layerId unique as a Digital Elevation Model, returns true is sucessful
    bool registerLayerAsDigitalElevationModel( const QString &layerId );

    //! Unregisters the layer with \a layerId unique as a Digital Elevation Model, does nothing if no valid layer Id
    void unRegisterLayerAsDigitalElevationModel( const QString &layerId );

    //! Returns whether the layrId is registered as a Digigtal Elevation Model
    bool isDigitalElevationModel( const QString &layerId ) const;

    //! Returns a pointer to a Digitial Elevation Model from a raster file with  \a uri
    static ReosDigitalElevationModelRaster *createRasterDigitalElevationModel( const QString &uri ) SIP_TRANSFER;

    //! Returns a pointer to a Digitial Elevation Model corresponding to the topest layer registered as DEM, caller take ownership
    ReosDigitalElevationModelRaster *getTopDigitalElevationModel() const SIP_SKIP;

    //! Returns a pointer to a Raster Digitial Elevation Model corresponding to \a layerId, caller take ownership. Returns nullptr if layer is not registered as DEM
    ReosDigitalElevationModelRaster *getRasterDigitalElevationModel( const QString &layerId ) const SIP_SKIP;

    //! Returns a pointer to a Mesh Digitial Elevation Model corresponding to \a layerId, caller take ownership. Returns nullptr if layer is not registered as DEM
    ReosDigitalElevationModel *getMeshDigitalElevationModelFrom( const QString &layerId, const QString zDataset ) const SIP_SKIP;

    //! Returns the list of layer Ids that are registered as Digital Elevation Model with associated name
    QMap<QString, QString> digitalElevationModelRasterList() const SIP_SKIP;

    //! Returns the list of layer Ids that are registered as Digital Elevation
    QStringList digitalElevationModelIds() const SIP_SKIP;

    //! Returns area of \a polygon considering the coordinate reference system \a crs. If no crs is provided, the crs of the project is used
    ReosArea polygonArea( const QPolygonF &polygon, const QString &crs = QString() ) const;

    //! Returns area of \a polygon considering the coordinate reference system \a crs.
    static ReosArea polygonAreaWithCrs( const QPolygonF &polygon, const QString &crs );

    //! Convert a length from meter to map unit considering the coordinate reference system of the project
    double convertLengthFromMeterToMapunit( double length );

    //! Returns encoded information about the GIS engine after saving GIS project int the \a path with the \a baseFileName
    ReosEncodedElement encode( const QString &path, const QString &baseFileName ) SIP_SKIP;

    //! Decode information about the GIS engine and load the GIS poject from the \a path with the \a baseFileName
    bool decode( const ReosEncodedElement &encodedElement, const QString &path, const QString &baseFileName ) SIP_SKIP;

    //! Clears the GIS project
    void clearProject();

    bool canBeRasterDem( const QString &uri ) const;

    //! Returns a coordinate transformer that can be used from other thread
    ReosCoordinateSystemTransformer getCoordinateTransformer() const SIP_SKIP;

    //! Opens a polygon vector layer from \a uri and returns a  list of its polygons and the related \a crs.
    static QList<QPolygonF> openPolygonVectorLayerSource( const QString &uri, QString &crs SIP_OUT, const QString &provider = QString(), const ReosMapExtent &mapExtent = ReosMapExtent() );

    //! Transform the source map extent \a sourceExtent to a map extent with crs \a crs
    static ReosMapExtent transformExtent( const ReosMapExtent &extent, const QString &crs ) SIP_SKIP;

    //! Transforms the map extent in the project coordinates system. It is supposed that \a extent contains the source CRS
    ReosMapExtent transformToProjectExtent( const ReosMapExtent &extent ) const SIP_SKIP;

    //! Transforms the \a extent in project coordinates in an extent in \a wktCrs, the returns extent contain the destination CRS reference
    ReosMapExtent transformFromProjectExtent( const ReosMapExtent &extent, const QString &wktCrs ) const SIP_SKIP;

    //! Transforms the \a sourcePoint from \a sourceCRS to project CRS
    QPointF transformToProjectCoordinates( const QString &sourceCRS, const QPointF &sourcePoint ) const;

    //! Transforms the spatial position \a position to project CRS
    QPointF transformToProjectCoordinates( const ReosSpatialPosition &position ) const;

    //! Transforms the \a sourcePoint from \a sourceCRS to project CRS
    QPolygonF transformToProjectCoordinates( const QString &sourceCRS, const QPolygonF &sourcePolygon ) const;

    //! Transforms the spatial position \a position to given \a crs
    static QPointF transformToCoordinates( const ReosSpatialPosition &position, const QString &destinationCrs );

    //! Calculates and returns distance in meters between \a point1 and \a point2 that are in \a pointsCrs coordinates system
    static double distance( const QPointF &point1, const QPointF &point2, const QString &pointCrs );

    //! Calculates and returns location of \a point from begining of \a polyline in meters, point and polyline are in \a crs coordinates system
    static double locateOnPolyline( const QPointF &point, const QPolygonF &polyline, const QString &crs );

    //! Sets and returns a point on \a polyline with \a distance from beginning in meters with returned point and \a polyline in \a crs coordinates
    static QPointF setPointOnPolyline( double distance, const QPolygonF &polyline, const QString &crs, int &segmentVertex );

    //! Transforms the \a sourcePolygon with crs \a sourceCrs  to given \a crs
    static QPolygonF transformToCoordinates( const QString &sourceCRS, const QPolygonF &sourcePolygon, const QString &destinationCrs );

    static double factorUnitToMeter( const QString &crs );

    /**
     * Transforms a raster extent \a extent in a destination extent \a with resolution \a resolX and \a resolY
     * Returns a resuling raster extent \a resultingExtent and a memory raster containing pairs (part,index) of the original raster
     * in each resulting cell.
     */
    static ReosRasterMemory<QList<QPair<double, QPoint> > > transformRasterExtent(
      const ReosRasterExtent &extent, const ReosMapExtent &destination, double resolX, double resolY, ReosRasterExtent &resultingExtent, bool &success
    ) SIP_SKIP;

    //! Returns the temporal range
    QPair<QDateTime, QDateTime> temporalRange() const;

    ReosTimeWindow mapTimeWindow() const SIP_SKIP;

    void setMapTimeWindow( const ReosTimeWindow &timeWindow ) SIP_SKIP;

    /**
     *  Creates new project file with the current project, returns true if succefull. if \a keepLayer is true,
     *  the layers currently prensent in the project will be added to the new project
     */
    static bool createProjectFile( const QString &projectFileName, bool keepLayer = false );
    static void addMeshLayerToExistingProject(
      const QString &projectFileName,
      const QString &layerName,
      const QString &uri,
      const ReosEncodedElement &meshFrameSymbology,
      const QMap<QString, ReosEncodedElement> &scalarSymbologies,
      const QMap<QString, ReosEncodedElement> &vectorSymbologies,
      const ReosDuration &timeStep,
      ReosModule::Message &message
    ) SIP_SKIP;

    static QString gisEngineName();
    static QString gisEngineVersion();
    static QString gisEngineLink();

    static QString wktEPSGCrs( int code );

  public slots:
    //! Sets the temporal range
    void setTemporalRange( const QDateTime &startTime, const QDateTime &endTime );

  signals:
    void crsChanged( const QString &wktCrs );
    void layerRemoved( const QString &layerId );
    void updated();
    void temporalRangeChanged( const QDateTime &startTime, const QDateTime &endTime );

  private slots:
    void onLayerRemoved( const QString &layerId );

  private:
    QAbstractItemModel *mAbstractLayerTreeModel;
    ReosDigitalElevationModelProvider *mDemProvider;
    QStringList mAsDEMRegisteredLayer;
    QString mCurrentCrs;

    void defaultstyleRasterLayer( QgsRasterLayer *layer );

    bool canBeRasterDem( QgsRasterLayer *layer ) const;
};

#endif // REOSGISENGINE_H
