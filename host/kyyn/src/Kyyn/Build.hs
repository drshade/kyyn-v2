{-# LANGUAGE CPP #-}
module Kyyn.Build (guestTemplateDirectory, hostRevision) where

guestTemplateDirectory :: Maybe FilePath
#ifdef KYYN_TEMPLATE_DIRECTORY
guestTemplateDirectory = Just KYYN_TEMPLATE_DIRECTORY
#else
guestTemplateDirectory = Nothing
#endif

-- The Git revision this host was built from; absent in a development build.
hostRevision :: Maybe String
#ifdef KYYN_REVISION
hostRevision = Just KYYN_REVISION
#else
hostRevision = Nothing
#endif
