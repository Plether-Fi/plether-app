-- Local test adapter: exercise the same deadline parser/cap/relay gate as KernelGateway.
-- No network, signer credentials, database, or production configuration.
{-# LANGUAGE PackageImports #-}
import qualified "base16-bytestring" Data.ByteString.Base16 as B16
import qualified Data.ByteString.Char8 as BS
import Plether.AA.Kernel (decodeKernelCalls)
import Plether.AA.Policy (capSponsorshipDeadlineForCalls, validateSubmissionHeadroomForCalls)
import System.Environment (getArgs)

main :: IO ()
main = do
  [now, expiry, calldata] <- getArgs
  bytes <- either fail pure $ B16.decode $ BS.pack calldata
  calls <- either (fail . show) pure $ decodeKernelCalls bytes
  bounded <- either (fail . show) pure $ capSponsorshipDeadlineForCalls (read expiry) calls
  either (fail . show) pure $ validateSubmissionHeadroomForCalls (read now) bounded calls
  print bounded
