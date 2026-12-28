module Plether.Perps.ClosedPriceGapSpec (spec) where

import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Plether.Perps.ClosedPriceGap
  ( planReopening
  , validateClosedPriceGapEvidence
  , validateReopeningHistory
  , withinWeeklyFxClosure
  )
import Plether.Perps.MarketCalendar (MarketClosure (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "withinWeeklyFxClosure" $ do
    it "accepts a Sunday migration gap inside the frozen FX session" $
      withinWeeklyFxClosure 1_788_088_740 1_788_123_600 `shouldBe` True

    it "rejects a range whose approved deadline crosses the Sunday reopen" $
      withinWeeklyFxClosure 1_788_088_740 1_788_123_601 `shouldBe` False

    it "matches core boundaries for the November DST transition" $ do
      withinWeeklyFxClosure 1793394000 1793570400 `shouldBe` True
      withinWeeklyFxClosure 1793393999 1793570400 `shouldBe` False
      withinWeeklyFxClosure 1793394000 1793570401 `shouldBe` False

    it "matches core boundaries for the March DST transition" $ do
      withinWeeklyFxClosure 1772834400 1773003600 `shouldBe` True
      withinWeeklyFxClosure 1772834399 1773003600 `shouldBe` False
      withinWeeklyFxClosure 1772834400 1773003601 `shouldBe` False

    it "matches core boundaries for the standard-time weekend" $ do
      withinWeeklyFxClosure 1794002400 1794175200 `shouldBe` True
      withinWeeklyFxClosure 1794002399 1794175200 `shouldBe` False
      withinWeeklyFxClosure 1794002400 1794175201 `shouldBe` False

    it "matches core boundaries for the daylight-time weekend" $ do
      withinWeeklyFxClosure 1783112400 1783285200 `shouldBe` True
      withinWeeklyFxClosure 1783112399 1783285200 `shouldBe` False
      withinWeeklyFxClosure 1783112400 1783285201 `shouldBe` False

    it "rejects ordinary weekday downtime" $
      withinWeeklyFxClosure 1_788_300_000 1_788_303_600 `shouldBe` False

  describe "validateClosedPriceGapEvidence" $ do
    let coverageEnd = 1_788_088_740
        checkedThrough = 1_788_100_000
        recoverBefore = 1_788_123_600
        latestPublishTime = 1_787_950_799
        emptySixFeedHistory = replicate 6 []

    it "accepts unanimous no-update evidence and a predating signed state" $
      validateClosedPriceGapEvidence
        coverageEnd
        checkedThrough
        recoverBefore
        latestPublishTime
        emptySixFeedHistory
        `shouldBe` Right ()

    it "rejects any component update inside the gap" $
      validateClosedPriceGapEvidence
        coverageEnd
        checkedThrough
        recoverBefore
        latestPublishTime
        ([coverageEnd + 60] : replicate 5 [])
        `shouldSatisfy` isLeft

    it "rejects missing feed evidence, a non-predating payload, and a late run" $ do
      validateClosedPriceGapEvidence
        coverageEnd checkedThrough recoverBefore latestPublishTime (replicate 5 [])
        `shouldSatisfy` isLeft
      validateClosedPriceGapEvidence
        coverageEnd checkedThrough recoverBefore coverageEnd emptySixFeedHistory
        `shouldSatisfy` isLeft
      validateClosedPriceGapEvidence
        coverageEnd recoverBefore recoverBefore latestPublishTime emptySixFeedHistory
        `shouldSatisfy` isLeft

  describe "planReopening" $ do
    let christmas = utc2026 12 24 22
        friday = utc2026 12 25 22
        sunday = utc2026 12 27 22
        holiday = MarketClosure christmas friday
        anchor = utc2026 12 25 12

    it "joins Christmas 2026 to the weekend and clips the freeze to the published anchor" $ do
      planReopening [holiday] anchor (sunday + 60) `shouldBe` Right (anchor, sunday)
      planReopening [] anchor (sunday + 60) `shouldSatisfy` isLeft

    it "merges overlapping holidays on either side of the weekend regardless of input order" $ do
      let extended = sunday + 3600
          windows = [MarketClosure (sunday - 60) extended, MarketClosure christmas (friday + 60)]
      planReopening windows anchor (extended + 60) `shouldBe` Right (anchor, extended)
      planReopening windows anchor (sunday + 60) `shouldSatisfy` isLeft

    it "rejects a one-minute live interval between the holiday and the weekend" $
      planReopening [MarketClosure christmas (friday - 60)] anchor (sunday + 60)
        `shouldSatisfy` isLeft

    it "uses independent New York boundaries across the 47-hour and 49-hour DST weekends" $ do
      let spring = utc2026 3 6 22
          springOpen = utc2026 3 8 21
          autumn = utc2026 10 30 21
          autumnOpen = utc2026 11 1 22
      planReopening [] spring (springOpen + 60) `shouldBe` Right (spring, springOpen)
      planReopening [] autumn (autumnOpen + 60) `shouldBe` Right (autumn, autumnOpen)

    it "allows a scheduled weekday holiday but rejects the same gap without a closure" $ do
      let start = utc2026 12 23 18
          reopen = utc2026 12 24 18
      planReopening [MarketClosure start reopen] start (reopen + 60) `shouldBe` Right (start, reopen)
      planReopening [] start (reopen + 60) `shouldSatisfy` isLeft

    it "keeps both FAD shoulders live and limits the pre-close portion to five minutes" $ do
      planReopening [] (friday - 300) (sunday + 60) `shouldBe` Right (friday, sunday)
      planReopening [] (friday - 360) (sunday + 60) `shouldSatisfy` isLeft
      planReopening [] friday sunday `shouldSatisfy` isLeft
      planReopening [] sunday (sunday + 300) `shouldSatisfy` isLeft

    it "requires aligned endpoints and at least one full minute after reopening" $ do
      planReopening [] (friday + 1) (sunday + 60) `shouldSatisfy` isLeft
      planReopening [] friday (sunday + 59) `shouldSatisfy` isLeft
      planReopening [] friday (sunday + 61) `shouldSatisfy` isLeft
      planReopening [] friday friday `shouldSatisfy` isLeft

    it "limits live coverage to one day and the entire gap to seven days" $ do
      let monday = utc2026 12 21 0
          nextMonday = utc2026 12 28 0
          longHoliday = MarketClosure monday friday
      planReopening [] friday (sunday + 86_400) `shouldBe` Right (friday, sunday)
      planReopening [] friday (sunday + 86_460) `shouldSatisfy` isLeft
      planReopening [longHoliday] monday nextMonday `shouldBe` Right (monday, sunday)
      planReopening [longHoliday] monday (nextMonday + 60) `shouldSatisfy` isLeft

  describe "validateReopeningHistory" $ do
    let freeze = utc2026 12 25 22
        reopen = utc2026 12 27 22
        end = reopen + 120
        preClose = [freeze - 120, freeze - 60]
        postOpen = [reopen, reopen + 60]
        expected = preClose <> postOpen
        validate = validateReopeningHistory (freeze - 120) freeze reopen end
        disagree timestamps = validate (timestamps : replicate 5 expected)

    it "requires exactly the live minutes on both sides, including the first minute of Sunday FAD" $ do
      validate (replicate 6 expected) `shouldBe` Right ()
      validateReopeningHistory freeze freeze reopen end (replicate 6 postOpen) `shouldBe` Right ()
      disagree postOpen `shouldSatisfy` isLeft
      disagree (preClose <> [reopen + 60]) `shouldSatisfy` isLeft

    it "rejects activity on even one feed at either edge of the frozen interval" $ do
      disagree (preClose <> [freeze] <> postOpen) `shouldSatisfy` isLeft
      disagree (preClose <> [reopen - 60] <> postOpen) `shouldSatisfy` isLeft

    it "rejects missing or extra feeds, duplicate or reordered minutes and the exclusive end" $ do
      validate (replicate 5 expected) `shouldSatisfy` isLeft
      validate (replicate 7 expected) `shouldSatisfy` isLeft
      validate (replicate 6 []) `shouldSatisfy` isLeft
      disagree (preClose <> [reopen, reopen]) `shouldSatisfy` isLeft
      disagree (preClose <> reverse postOpen) `shouldSatisfy` isLeft
      disagree (expected <> [end]) `shouldSatisfy` isLeft

    it "rejects invalid bounds even when the timestamp lists agree" $ do
      validateReopeningHistory freeze freeze reopen reopen (replicate 6 []) `shouldSatisfy` isLeft
      validateReopeningHistory freeze freeze reopen (end + 1) (replicate 6 postOpen) `shouldSatisfy` isLeft
      validateReopeningHistory reopen reopen reopen end (replicate 6 postOpen) `shouldSatisfy` isLeft

utc2026 :: Int -> Int -> Int -> Integer
utc2026 month day hour =
  floor $ utcTimeToPOSIXSeconds $
    UTCTime (fromGregorian 2026 month day) (secondsToDiffTime (fromIntegral hour * 3600))

isLeft :: Either value result -> Bool
isLeft = either (const True) (const False)
