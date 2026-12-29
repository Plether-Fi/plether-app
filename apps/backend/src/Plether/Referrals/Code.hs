module Plether.Referrals.Code
  ( normalizeReferralCode
  , isValidReferralCode
  , generateReferralCode
  , reservedReferralCodes
  , crockfordBase32Alphabet
  ) where

import Crypto.Random (getRandomBytes)
import Data.Bits ((.&.), shiftL, shiftR)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isDigit)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)

-- | 32-character Crockford Base32 alphabet (no ambiguous i, l, o, u).
-- 8 characters = 40 bits (~1.1 trillion collision-resistant codes) with zero modulo bias.
crockfordBase32Alphabet :: Text
crockfordBase32Alphabet = "0123456789abcdefghjkmnpqrstvwxyz"

-- | Top-level application and static route slugs that cannot be claimed as referral codes.
reservedReferralCodes :: Set.Set Text
reservedReferralCodes =
  Set.fromList
    [ "api"
    , "app"
    , "archive"
    , "assets"
    , "admin"
    , "discord"
    , "divisions"
    , "docs"
    , "execution"
    , "exit"
    , "health"
    , "infra"
    , "insights"
    , "keepers"
    , "leaderboard"
    , "liquidity"
    , "manifesto"
    , "media-kit"
    , "methodology"
    , "null"
    , "og"
    , "oracle"
    , "perps"
    , "plether"
    , "privacy"
    , "protocol"
    , "referrals"
    , "register"
    , "results"
    , "risk"
    , "sponsored"
    , "terms"
    , "trading-accounts"
    , "treasury"
    , "undefined"
    , "vaults"
    , "wallets"
    ]

-- | Normalize and validate a referral code (both auto-generated and custom partner slugs).
-- Canonical format: lowercase ASCII, 3..32 chars, starting with [a-z0-9] and containing only [a-z0-9_-].
normalizeReferralCode :: Text -> Either Text Text
normalizeReferralCode raw =
  let normalized = T.toLower $ T.strip raw
      len = T.length normalized
   in if len < 3 || len > 32
        then Left "Referral code must be between 3 and 32 characters."
        else case T.uncons normalized of
          Nothing -> Left "Referral code is required."
          Just (firstChar, _)
            | not (isAsciiLower firstChar || isDigit firstChar) ->
                Left "Referral code must start with a letter or digit."
            | not (T.all isAllowedCodeChar normalized) ->
                Left "Referral code may contain only letters, digits, hyphens, and underscores."
            | Set.member normalized reservedReferralCodes ->
                Left "Referral code uses a reserved identifier."
            | otherwise -> Right normalized
  where
    isAllowedCodeChar c = isAsciiLower c || isDigit c || c == '-' || c == '_'

isValidReferralCode :: Text -> Bool
isValidReferralCode = either (const False) (const True) . normalizeReferralCode

-- | Generate a cryptographically random 8-character Crockford Base32 code (40 bits).
generateReferralCode :: IO Text
generateReferralCode = do
  bytes <- getRandomBytes 5 :: IO BS.ByteString
  let bits = BS.foldl' (\acc b -> (acc `shiftL` 8) + fromIntegral b) (0 :: Word64) bytes
      pick idx = T.index crockfordBase32Alphabet (fromIntegral ((bits `shiftR` (idx * 5)) .&. 0x1f))
      candidate = T.pack [pick idx | idx <- [7, 6 .. 0]]
  if isValidReferralCode candidate
    then pure candidate
    else generateReferralCode
