module Plether.Api.BackgroundWorkers
  ( StartupPolicy (..)
  , resolveStartupPolicy
  ) where

data StartupPolicy = StartupPolicy
  { spBackgroundWorkersEnabled :: Bool
  } deriving stock (Eq, Show)

resolveStartupPolicy :: Maybe String -> Either String StartupPolicy
resolveStartupPolicy workersFlag =
  StartupPolicy <$> parseFlag "API_BACKGROUND_WORKERS_ENABLED" True workersFlag
 where
  parseFlag _ fallback Nothing = Right fallback
  parseFlag _ _ (Just "true") = Right True
  parseFlag _ _ (Just "false") = Right False
  parseFlag name _ _ = Left $ name <> " must be exactly true or false"
