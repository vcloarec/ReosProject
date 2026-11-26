/***************************************************************************
  reostopographycollection.cpp - ReosTopographyCollection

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
#include "reostopographycollection.h"

#include <QMimeData>

#include "reostopographycollection_p.h"
#include "reosgisengine.h"
#include "reosparameter.h"

ReosTopographyCollection *ReosTopographyCollection::createTopographyCollection( ReosGisEngine *gisEngine, QObject *parent )
{
  return new ReosTopographyCollection_p( gisEngine, parent );
}

ReosTopographyCollection *ReosTopographyCollection::createTopographyCollection( const ReosEncodedElement &element, ReosGisEngine *gisEngine, QObject *parent )
{
  return new ReosTopographyCollection_p( element, gisEngine, parent );
}

int ReosTopographyCollection::topographyCount() const
{
  return static_cast<int>( mTopographyDescriptions.size() );
}

QString ReosTopographyCollection::topographyName( int index ) const
{
  return mTopographyDescriptions.at( static_cast<size_t>( index ) )->name( mGisEngine );
}


QString ReosTopographyCollection::topographyId( int index ) const
{
  return mTopographyDescriptions.at( static_cast<size_t>( index ) )->id();
}

void ReosTopographyCollection::insertTopography( int index, const QString &topographyId )
{
  std::unique_ptr<ReosTopographyDescriptionRaster> newTopo( new ReosTopographyDescriptionRaster( topographyId ) );
  mTopographyDescriptions.insert( mTopographyDescriptions.begin() + static_cast<size_t>( index ), std::move( newTopo ) );
  emit dataChanged();
}

void ReosTopographyCollection::insertMeshTopography( int index, const QString &topographyId, const QString &zDatasetName )
{
  std::unique_ptr<ReosTopographyDescriptionMesh> newTopo( new ReosTopographyDescriptionMesh( topographyId, zDatasetName ) );
  mTopographyDescriptions.insert( mTopographyDescriptions.begin() + static_cast<size_t>( index ), std::move( newTopo ) );
  emit dataChanged();
}

void ReosTopographyCollection::removeTopography( int index )
{
  mTopographyDescriptions.erase( mTopographyDescriptions.begin() + static_cast<size_t>( index ) );
  emit dataChanged();
}

void ReosTopographyCollection::removeTopography( const QString &topographyId )
{
  for ( auto mTopographyDescription = mTopographyDescriptions.begin(); mTopographyDescription != mTopographyDescriptions.end(); ++mTopographyDescription )
  {
    if ( ( *mTopographyDescription )->id() == topographyId )
    {
      mTopographyDescriptions.erase( mTopographyDescription );
      emit dataChanged();
      return;
    }
  }
}

void ReosTopographyCollection::moveTopoGraphyTo( const QString &topographyId, int destIndex )
{
  for ( auto mTopographyDescription = mTopographyDescriptions.begin(); mTopographyDescription != mTopographyDescriptions.end(); ++mTopographyDescription )
  {
    if ( ( *mTopographyDescription )->id() == topographyId )
    {
      std::unique_ptr<ReosTopographyDescription> topo( std::move( *mTopographyDescription ) );
      mTopographyDescriptions.erase( mTopographyDescription );
      mTopographyDescriptions.insert( mTopographyDescriptions.begin() + static_cast<size_t>( destIndex ), std::move( topo ) );
      emit dataChanged();
      return;
    }
  }
}

bool ReosTopographyCollection::contains( const QString &topographyId ) const
{
  for ( auto mTopographyDescription = mTopographyDescriptions.begin(); mTopographyDescription != mTopographyDescriptions.end(); ++mTopographyDescription )
  {
    if ( ( *mTopographyDescription )->id() == topographyId )
      return true;
  }

  return false;
}

QPixmap ReosTopographyCollection::icon( const QString &layerId ) const
{
  ReosGisEngine::LayerType layerType = mGisEngine->layerType( layerId );

  switch ( layerType )
  {
    case ReosGisEngine::NoLayer:
      break;
    case ReosGisEngine::VectorLayer:
      break;
    case ReosGisEngine::RasterLayer:
      return QPixmap( QStringLiteral( ":/images/layerRaster.svg" ) );
      break;
    case ReosGisEngine::MeshLayer:
      break;
    case ReosGisEngine::NotSupported:
      break;
  }

  return QPixmap();
}

ReosEncodedElement ReosTopographyCollection::encode() const
{
  ReosEncodedElement element( QStringLiteral( "topography-collection" ) );

  QList<ReosEncodedElement> encodedDescritpions;
  for ( std::unique_ptr<ReosTopographyDescription> const &description : mTopographyDescriptions )
  {
    encodedDescritpions.append( description->encode() );
  }
  element.addListEncodedData( QStringLiteral( "topography-descriptions" ), encodedDescritpions );
  //element.addData( QStringLiteral( "topography-id" ), mTopographyIds );
  element.addEncodedData( QStringLiteral( "auto-apply" ), mAutoApply->encode() );
  return element;
}

ReosTopographyCollection::ReosTopographyCollection( ReosGisEngine *gisEngine, QObject *parent )
  : ReosDataObject( parent )
  , mGisEngine( gisEngine )
  , mAutoApply( new ReosParameterBoolean( tr( "Auto apply topographies" ), false, this ) )
{
  mAutoApply->setValue( false );
  if ( mGisEngine )
  {
    connect( gisEngine, &ReosGisEngine::layerRemoved, this, [this]( const QString &layerId ) {
      mTopographyDescriptions.erase( std::remove_if( mTopographyDescriptions.begin(), mTopographyDescriptions.end(), [layerId]( const std::unique_ptr<ReosTopographyDescription> &description ) { return description->id() == layerId; } ), mTopographyDescriptions.end() );
    } );
  }
}

ReosTopographyCollection::ReosTopographyCollection( const ReosEncodedElement &element, ReosGisEngine *gisEngine, QObject *parent )
  : ReosTopographyCollection( gisEngine, parent )
{
  mAutoApply = ReosParameterBoolean::decode( element.getEncodedData( QStringLiteral( "auto-apply" ) ), false, tr( "Auto apply topographies" ), this );
  if ( !mAutoApply->isValid() )
    mAutoApply->setValue( false );

  if ( element.description() == QStringLiteral( "topography-collection" ) )
  {
    if ( element.hasEncodedData( u"topography-id"_s ) ) //to keep compatibility with old version
    {
      QStringList topoIds;
      element.getData( u"topography-id"_s, topoIds );
      for ( const QString &id : std::as_const((topoIds ))
        mTopographyDescriptions.push_back( std::unique_ptr<ReosTopographyDescription>( new ReosTopographyDescriptionRaster( id ) ) );
    }

    if ( element.hasEncodedData( u"topography-descriptions"_s ) )
    {
      QList<ReosEncodedElement> encodedDescriptions = element.getListEncodedData( u"topography-descriptions"_s );
      for ( const ReosEncodedElement &encodedDescription : encodedDescriptions )
      {
        std::unique_ptr<ReosTopographyDescription> description = ReosTopographyDescription::decode( encodedDescription );
        if ( description )
          mTopographyDescriptions.push_back( std::move( description ) );
      }
    }

    size_t i = 0;
    while ( i < mTopographyDescriptions.size() )
    {
      if ( !mGisEngine->hasValidLayer( mTopographyDescriptions.at( i )->id() ) )
        mTopographyDescriptions.erase( mTopographyDescriptions.begin() + i );
      else
        ++i;
    }
  }
}

ReosGisEngine *ReosTopographyCollection::gisEngine() const
{
  return mGisEngine;
}

ReosParameterBoolean *ReosTopographyCollection::autoApply() const
{
  return mAutoApply;
}

ReosTopographyCollectionListModel::ReosTopographyCollectionListModel( ReosTopographyCollection *collection, QObject *parent )
  : QAbstractListModel( parent )
  , mCollection( collection )
{
  connect( collection, &ReosDataObject::dataChanged, this, &ReosTopographyCollectionListModel::onCollectionChanged );
}

QModelIndex ReosTopographyCollectionListModel::index( int row, int column, const QModelIndex & ) const
{
  return createIndex( row, column );
}

QModelIndex ReosTopographyCollectionListModel::parent( const QModelIndex & ) const
{
  return QModelIndex();
}

int ReosTopographyCollectionListModel::rowCount( const QModelIndex & ) const
{
  return mCollection->topographyCount();
}

int ReosTopographyCollectionListModel::columnCount( const QModelIndex & ) const
{
  return 1;
}

QVariant ReosTopographyCollectionListModel::data( const QModelIndex &index, int role ) const
{
  if ( !index.isValid() )
    return QVariant();

  if ( index.row() < 0 || index.row() >= mCollection->topographyCount() )
    return QVariant();

  if ( role == Qt::DisplayRole )
    return mCollection->topographyName( index.row() );

  if ( role == Qt::DecorationRole )
    return mCollection->icon( mCollection->topographyId( index.row() ) );

  return QVariant();
}

Qt::ItemFlags ReosTopographyCollectionListModel::flags( const QModelIndex &index ) const
{
  if ( index.isValid() )
    return Qt::ItemIsDropEnabled | Qt::ItemIsDragEnabled | QAbstractListModel::flags( index );
  else
    return Qt::ItemIsDropEnabled | QAbstractListModel::flags( index );
}

QStringList ReosTopographyCollectionListModel::mimeTypes() const
{
  QStringList types;
  types << QStringLiteral( "application/vnd.text.list" );
  return types;
}

QMimeData *ReosTopographyCollectionListModel::mimeData( const QModelIndexList &indexes ) const
{
  QMimeData *mimeData = new QMimeData();
  QByteArray encodedData;

  QDataStream stream( &encodedData, QIODevice::WriteOnly );

  for ( const QModelIndex &index : indexes )
  {
    if ( index.isValid() )
    {
      QString text = mCollection->topographyId( index.row() );
      stream << text;
    }
  }

  mimeData->setData( QStringLiteral( "application/vnd.text.list" ), encodedData );
  return mimeData;
}

Qt::DropActions ReosTopographyCollectionListModel::supportedDropActions() const
{
  return Qt::MoveAction;
}

Qt::DropActions ReosTopographyCollectionListModel::supportedDragActions() const
{
  return Qt::MoveAction;
}

bool ReosTopographyCollectionListModel::canDropMimeData( const QMimeData *data, Qt::DropAction action, int, int, const QModelIndex &parent ) const
{
  return ( !parent.isValid() && action == Qt::MoveAction && data->hasFormat( QStringLiteral( "application/vnd.text.list" ) ) );
}

bool ReosTopographyCollectionListModel::dropMimeData( const QMimeData *data, Qt::DropAction action, int row, int, const QModelIndex &parent )
{
  if ( parent.isValid() || action != Qt::MoveAction || !data->hasFormat( QStringLiteral( "application/vnd.text.list" ) ) )
    return false;

  QByteArray encodedData = data->data( "application/vnd.text.list" );
  QDataStream stream( &encodedData, QIODevice::ReadOnly );
  QString id;
  stream >> id;

  mCollection->removeTopography( id );
  mCollection->insertTopography( row, id );
  return true;
}

void ReosTopographyCollectionListModel::onCollectionChanged()
{
  beginResetModel();
  endResetModel();
}

ReosTopographyDescription::ReosTopographyDescription()
{
}

ReosTopographyDescription::~ReosTopographyDescription()
{
}

std::unique_ptr<ReosTopographyDescription> ReosTopographyDescription::decode( const ReosEncodedElement &element )
{
  if ( element.description() == u"raster-topography"_s )
    return std::unique_ptr<ReosTopographyDescription>( new ReosTopographyDescriptionRaster( element ) );

  return nullptr;
}

ReosTopographyDescriptionRaster::ReosTopographyDescriptionRaster( const QString &layerId )
{
  mLayerId = layerId;
}

ReosTopographyDescriptionRaster::ReosTopographyDescriptionRaster( const ReosEncodedElement &element )
{
  if ( element.description() == u"raster-topography"_s )
  {
    element.getData( QStringLiteral( "layer-id" ), mLayerId );
  }
}

QString ReosTopographyDescriptionRaster::name( ReosGisEngine *engine ) const
{
  return engine->layerName( mLayerId );
}

Reos::TopographyType ReosTopographyDescriptionRaster::type() const
{
  return Reos::TopographyType::Raster;
}

ReosDigitalElevationModel *ReosTopographyDescriptionRaster::createDem( ReosGisEngine *gisEngine ) const
{
  return gisEngine->getDigitalElevationModelFromRaster( mLayerId );
}

ReosEncodedElement ReosTopographyDescriptionRaster::encode() const
{
  ReosEncodedElement ret( u"raster-topography"_s );
  ret.addData( QStringLiteral( "layer-id" ), mLayerId );

  return ret;
}

ReosTopographyDescriptionMesh::ReosTopographyDescriptionMesh( const QString &layerId, const QString &zDatasetName )
  : mLayerId( layerId )
  , mDatasetName( zDatasetName )
{
}

ReosTopographyDescriptionMesh::ReosTopographyDescriptionMesh( const ReosEncodedElement &element )
{
  if ( element.description() == u"raster-topography"_s )
  {
    element.getData( QStringLiteral( "layer-id" ), mLayerId );
    element.getData( QStringLiteral( "z-dataset-name" ), mDatasetName );
  }
}

QString ReosTopographyDescriptionMesh::name( ReosGisEngine *gisEngine ) const
{
  return gisEngine->layerName( mLayerId );
}

Reos::TopographyType ReosTopographyDescriptionMesh::type() const
{
  return Reos::TopographyType::Mesh;
}

ReosDigitalElevationModel *ReosTopographyDescriptionMesh::createDem( ReosGisEngine *gisEngine ) const
{
  return gisEngine->getDigitalElevationModelFromMesh( mLayerId, mDatasetName );
}

QString ReosTopographyDescriptionMesh::id() const
{
  return mLayerId;
}

ReosEncodedElement ReosTopographyDescriptionMesh::encode() const
{
  ReosEncodedElement ret( u"mesh-topography"_s );
  ret.addData( QStringLiteral( "layer-id" ), mLayerId );
  ret.addData( QStringLiteral( "z-dataset-name" ), mDatasetName );

  return ret;
}
