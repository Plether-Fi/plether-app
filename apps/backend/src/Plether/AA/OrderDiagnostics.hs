module Plether.AA.OrderDiagnostics
  ( executionFailureReason
  ) where

import Data.Text (Text)
import qualified Data.Text as T

executionFailureReason :: Text -> Text
executionFailureReason err
  | "insufficient funds" `T.isInfixOf` T.toLower err = "KEEPER_INSUFFICIENT_FUNDS"
  | "timeout" `T.isInfixOf` T.toLower err = "KEEPER_RPC_TIMEOUT"
  | otherwise = "KEEPER_EXECUTION_FAILED"
