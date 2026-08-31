{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Codec.FFmpeg.Display where

import Codec.FFmpeg.Common (av_malloc)
import Codec.FFmpeg.Enums (AVFrameSideDataType (..), AVPacketSideDataType (..), avFrameDataDisplaymatrix, avPktDataDisplaymatrix)
import Codec.FFmpeg.Types
  ( AVCodecContext (..),
    AVFrame (..),
    AVFrameSideData (..),
    AVPacket (..),
    AVPacketSideData (..),
    getAVCodecContextSideData,
    getContextSideData,
    getNbSideData,
    getPtr,
  )
import Control.Applicative ((<|>))
import Control.Monad.Trans.Maybe (MaybeT (MaybeT), runMaybeT)
import Foreign (alloca)
import Foreign.C.Types
import Foreign.Ptr
import Foreign.Storable

foreign import ccall "av_packet_get_side_data"
  av_packet_get_side_data :: AVPacket -> AVPacketSideDataType -> Ptr CSize -> IO (Ptr AVPacketSideData)

getAVPacketSideData :: AVPacket -> AVPacketSideDataType -> IO (Maybe AVPacketSideData)
getAVPacketSideData packet tp = do
  alloca $ \pSize -> do
    sdPtr <- av_packet_get_side_data packet tp pSize
    sideDataFromPtr sdPtr

foreign import ccall "av_frame_get_side_data"
  av_frame_get_side_data :: AVFrame -> AVFrameSideDataType -> IO (Ptr AVFrameSideData)

getAVPacketSideDataFromContext :: AVCodecContext -> AVPacketSideDataType -> IO (Maybe AVPacketSideData)
getAVPacketSideDataFromContext ctx tp = do
  csd <- getContextSideData ctx
  nb <- getNbSideData ctx
  sdPtr <- av_packet_side_data_get csd nb tp
  sideDataFromPtr sdPtr

foreign import ccall "av_packet_side_data_get"
  av_packet_side_data_get :: Ptr AVPacketSideData -> CInt -> AVPacketSideDataType -> IO (Ptr AVPacketSideData)

getAVFrameSideData :: AVFrame -> AVFrameSideDataType -> IO (Maybe AVFrameSideData)
getAVFrameSideData frame tp = do
  sdPtr <- av_frame_get_side_data frame tp
  sideDataFromPtr sdPtr

sideDataFromPtr :: (Storable a) => Ptr a -> IO (Maybe a)
sideDataFromPtr sdPtr =
  if sdPtr == nullPtr
    then pure Nothing
    else
      Just <$> peek sdPtr

-- double av_display_rotation_get(const int32_t matrix[9]);

foreign import ccall "av_display_rotation_get"
  av_display_rotation_get :: Ptr () -> IO CDouble

type DisplayRotationDegrees = Integer

getDisplayRotationFromPacket :: AVPacket -> IO (Maybe DisplayRotationDegrees)
getDisplayRotationFromPacket avp = do
  msidedata <- getAVPacketSideData avp avPktDataDisplaymatrix
  case msidedata of
    Nothing -> pure Nothing
    Just avpsd -> do
      rot <- av_display_rotation_get (avpsd.data_)
      pure $ if isNaN rot then Nothing else Just (round rot)

getDisplayRotationFromFrame :: AVFrame -> IO (Maybe DisplayRotationDegrees)
getDisplayRotationFromFrame avf = do
  msidedata <- getAVFrameSideData avf avFrameDataDisplaymatrix
  case msidedata of
    Nothing -> pure Nothing
    Just avfsd -> do
      rot <- av_display_rotation_get (avfsd.data_)
      pure $ if isNaN rot then Nothing else Just (round rot)

getDisplayRotationFromCodecContext :: AVCodecContext -> IO (Maybe DisplayRotationDegrees)
getDisplayRotationFromCodecContext avcc = do
  msidedata <- getAVPacketSideDataFromContext avcc avPktDataDisplaymatrix
  case msidedata of
    Nothing -> pure Nothing
    Just avccsd -> do
      rot <- av_display_rotation_get (avccsd.data_)
      pure $ if isNaN rot then Nothing else Just (round rot)

extractDisplayRotation :: AVCodecContext -> AVPacket -> AVFrame -> IO (Maybe DisplayRotationDegrees)
extractDisplayRotation avcc avp avf = runMaybeT $ do
  MaybeT (getDisplayRotationFromFrame avf) <|> MaybeT (getDisplayRotationFromPacket avp) <|> MaybeT (getDisplayRotationFromCodecContext avcc)

displayRotationCSize :: CSize
displayRotationCSize = fromIntegral (sizeOf (1 :: CInt) * 9)

newtype DisplayRotation = DisplayRotation (Ptr ()) deriving (Storable)

foreign import ccall "av_display_rotation_set"
  av_display_rotation_set :: DisplayRotation -> CDouble -> IO ()

setDisplayRotation :: AVFrame -> Double -> IO ()
setDisplayRotation frame angle = do
  arr <- DisplayRotation <$> av_frame_new_side_data frame avFrameDataDisplaymatrix displayRotationCSize
  av_display_rotation_set arr (CDouble angle)

foreign import ccall "av_frame_new_side_data" 
  av_frame_new_side_data :: AVFrame ->  AVFrameSideDataType -> CSize -> IO (Ptr ())-- AV_FRAME_DATA_DISPLAYMATRIX, sizeof(int32_t) * 9);

foreign import ccall "av_packet_add_side_data"
  av_packet_add_side_data :: AVPacket -> AVPacketSideDataType -> Ptr () -> CSize -> IO ()

addPacketSideData :: AVPacket -> DisplayRotation -> IO ()
addPacketSideData avs (DisplayRotation ptr) = av_packet_add_side_data avs avPktDataDisplaymatrix (castPtr ptr) displayRotationCSize

foreign import ccall "av_packet_side_data_add"
  av_packet_side_data_add :: Ptr (Ptr AVPacketSideData) -> Ptr CInt -> AVPacketSideDataType -> Ptr () -> CSize -> CInt -> IO (Ptr AVPacketSideData)

addCodecContextSideData :: AVCodecContext -> DisplayRotation -> IO (Ptr AVPacketSideData)
addCodecContextSideData avc (DisplayRotation ptr) = do
  let (sideDataPtrPtr, nbSdPtr) = getAVCodecContextSideData (getPtr avc)
  av_packet_side_data_add sideDataPtrPtr nbSdPtr avPktDataDisplaymatrix (castPtr ptr) displayRotationCSize 0
