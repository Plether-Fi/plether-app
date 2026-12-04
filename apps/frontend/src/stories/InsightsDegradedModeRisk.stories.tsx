import type { Meta, StoryObj } from '@storybook/react-vite'
import { MemoryRouter } from 'react-router-dom'
import type { LiquidityDegradedRiskResponse } from '../../../insights/src/api/liquidity'
import { DegradedModeRiskSection } from '../../../insights/src/components/DegradedModeRiskSection'
import './InsightsPositionBreakdown.css'

const SAMPLE_LIVE_TRIGGER: LiquidityDegradedRiskResponse = {
  network: {
    chainId: 421614,
    releaseVersion: 'v2.1.0',
    settlementAssetSymbol: 'USDG',
  },
  observedAt: '2026-12-04T11:20:00Z',
  observedBlock: '340128940',
  candidateAccountsScanned: 18,
  stressPassTopN: 20,
  stressPassEvaluated: 6,
  pool: {
    status: 'healthy',
    degradedMode: false,
    poolAssets: '1042000000000', // $1.042M
    effectiveSolvencyAssets: '1015000000000', // $1.015M (E)
    maxLiabilityAssets: '980000000000', // $980k (L)
    totalTraderClaimsAssets: '27000000000', // $27k
    withdrawalReservedAssets: '120000000000', // $120k
    freeAssets: '895000000000', // $895k
    settlementBufferBps: 25,
    settlementBufferAssets: '2450000000', // $2.45k (B)
    headroomAssets: '35000000000', // +$35k (E - L)
    headroomPctOfLiabilityBps: 357, // +3.57%
    recapitalizationShortfallAssets: '0',
    longMaxProfitAssets: '980000000000', // $980k
    shortMaxProfitAssets: '975000000000', // $975k (99.5% pinned!)
    longOpenInterest: '1420000000000000000000000',
    shortOpenInterest: '1410000000000000000000000',
    longTotalMargin: '112000000000',
    shortTotalMargin: '198000000000',
    liabilityFloorAssets: '975000000000',
    dominantSide: 'long',
    livePrice: '98840000', // plDXY 101.1600
    livePriceSource: 'pyth_hermes',
    livePricePublishTime: 1796383192,
    livePricePublishTimeUtc: '2026-12-04T11:19:52Z',
    lastMarkPrice: '100120000', // plDXY 99.8800 (stale mark before next tx!)
    markDriftBps: -128,
  },
  summary: {
    totalOpenPositions: 6,
    singleTriggerCount: 1,
    closeTriggerCount: 1,
    liquidationTriggerCount: 0,
    nearTriggerCount: 2,
    stress1PctTriggerCount: 1,
    stress2PctTriggerCount: 1,
    clusterContributorCount: 4,
    anchorCount: 5,
    recoveryCandidateCount: 0,
    collectiveHeadroomConsumedAssets: '91200000000',
    collectiveLongHeadroomConsumedAssets: '86800000000',
    collectiveShortHeadroomConsumedAssets: '4400000000',
    collectiveLongContributorCount: 3,
    collectiveShortContributorCount: 1,
    collectiveExceedsHeadroom: true,
    collectiveLongExceedsHeadroom: true,
    collectiveShortExceedsHeadroom: false,
    minClosesToExhaustHeadroom: 1,
    topExhaustionConsumedAssets: '38500000000',
    scannedLongMaxProfitAssets: '980000000000',
    scannedShortMaxProfitAssets: '975000000000',
    longLiabilityCoverageBps: 10000,
    shortLiabilityCoverageBps: 10000,
    completeLiabilityCoverage: true,
  },
  positions: [
    {
      account: '0x1111111111111111111111111111111111111111',
      discordUsername: 'macro_whale',
      side: 'long',
      size: '520000000000000000000000',
      notionalAssets: '513968000000',
      marginAssets: '42000000000',
      entryPrice: '101420000',
      maxProfitAssets: '460000000000',
      maxProfitShareOfLiabilityBps: 4694,
      maxProfitShareOfSideBps: 4694,
      unrealizedPnlAssets: '44800000000',
      closePreviewValid: true,
      closePreviewInvalidReason: null,
      freshTraderPayoutAssets: '43500000000',
      immediatePayoutAssets: '43500000000',
      deferredPayoutAssets: '0',
      closeTriggersDegradedMode: true,
      closePostOpDegradedMode: true,
      effectiveAssetsAfterClose: '971500000000',
      maxLiabilityAfterClose: '975000000000', // LONG drops to 520k, so opposing SHORT pins L at 975k -> E_after < L_after
      headroomAfterCloseAssets: '-3500000000',
      headroomDeltaAssets: '-38500000000',
      headroomConsumedAssets: '38500000000',
      shareOfHeadroomConsumedBps: 11000,
      liquidatableNow: false,
      liquidationTriggersDegradedMode: false,
      liquidationPostOpDegradedMode: false,
      liquidationHeadroomAfterAssets: '35000000000',
      liquidationFreshPayoutAssets: '0',
      actionType: 'close',
      stressChecks: [
        {
          basketDeltaBps: -100,
          stressPrice: '97851600',
          valid: true,
          triggersDegradedMode: true,
          postOpDegradedMode: true,
          headroomAfterAssets: '-13600000000',
          freshTraderPayoutAssets: '48600000000',
        },
        {
          basketDeltaBps: -200,
          stressPrice: '96863200',
          valid: true,
          triggersDegradedMode: true,
          postOpDegradedMode: true,
          headroomAfterAssets: '-18700000000',
          freshTraderPayoutAssets: '53700000000',
        },
      ],
      triggersAtStress1Pct: true,
      triggersAtStress2Pct: true,
      resolvesDegradedMode: false,
      isLiabilityAnchor: true,
      severity: 'critical',
    },
    {
      account: '0x2222222222222222222222222222222222222222',
      discordUsername: 'dxy_momentum',
      side: 'long',
      size: '410000000000000000000000',
      notionalAssets: '405244000000',
      marginAssets: '34000000000',
      entryPrice: '100950000',
      maxProfitAssets: '340000000000',
      maxProfitShareOfLiabilityBps: 3469,
      maxProfitShareOfSideBps: 3469,
      unrealizedPnlAssets: '31200000000',
      closePreviewValid: true,
      closePreviewInvalidReason: null,
      freshTraderPayoutAssets: '30600000000',
      immediatePayoutAssets: '30600000000',
      deferredPayoutAssets: '0',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      effectiveAssetsAfterClose: '984400000000',
      maxLiabilityAfterClose: '980000000000',
      headroomAfterCloseAssets: '4400000000',
      headroomDeltaAssets: '-30600000000',
      headroomConsumedAssets: '30600000000',
      shareOfHeadroomConsumedBps: 8743,
      liquidatableNow: false,
      liquidationTriggersDegradedMode: false,
      liquidationPostOpDegradedMode: false,
      liquidationHeadroomAfterAssets: '35000000000',
      liquidationFreshPayoutAssets: '0',
      actionType: 'close',
      stressChecks: [
        {
          basketDeltaBps: -100,
          stressPrice: '97851600',
          valid: true,
          triggersDegradedMode: true,
          postOpDegradedMode: true,
          headroomAfterAssets: '-1600000000',
          freshTraderPayoutAssets: '36600000000',
        },
        {
          basketDeltaBps: -200,
          stressPrice: '96863200',
          valid: true,
          triggersDegradedMode: true,
          postOpDegradedMode: true,
          headroomAfterAssets: '-5700000000',
          freshTraderPayoutAssets: '40700000000',
        },
      ],
      triggersAtStress1Pct: true,
      triggersAtStress2Pct: true,
      resolvesDegradedMode: false,
      isLiabilityAnchor: true,
      severity: 'high',
    },
    {
      account: '0x3333333333333333333333333333333333333333',
      discordUsername: 'fx_carry_fund',
      side: 'long',
      size: '210000000000000000000000',
      notionalAssets: '207564000000',
      marginAssets: '21000000000',
      entryPrice: '100220000',
      maxProfitAssets: '180000000000',
      maxProfitShareOfLiabilityBps: 1837,
      maxProfitShareOfSideBps: 1837,
      unrealizedPnlAssets: '18200000000',
      closePreviewValid: true,
      closePreviewInvalidReason: null,
      freshTraderPayoutAssets: '17700000000',
      immediatePayoutAssets: '17700000000',
      deferredPayoutAssets: '0',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      effectiveAssetsAfterClose: '997300000000',
      maxLiabilityAfterClose: '980000000000',
      headroomAfterCloseAssets: '17300000000',
      headroomDeltaAssets: '-17700000000',
      headroomConsumedAssets: '17700000000',
      shareOfHeadroomConsumedBps: 5057,
      liquidatableNow: false,
      liquidationTriggersDegradedMode: false,
      liquidationPostOpDegradedMode: false,
      liquidationHeadroomAfterAssets: '35000000000',
      liquidationFreshPayoutAssets: '0',
      actionType: 'close',
      stressChecks: [
        {
          basketDeltaBps: -100,
          stressPrice: '97851600',
          valid: true,
          triggersDegradedMode: false,
          postOpDegradedMode: false,
          headroomAfterAssets: '11200000000',
          freshTraderPayoutAssets: '23800000000',
        },
        {
          basketDeltaBps: -200,
          stressPrice: '96863200',
          valid: true,
          triggersDegradedMode: true,
          postOpDegradedMode: true,
          headroomAfterAssets: '-900000000',
          freshTraderPayoutAssets: '35900000000',
        },
      ],
      triggersAtStress1Pct: false,
      triggersAtStress2Pct: true,
      resolvesDegradedMode: false,
      isLiabilityAnchor: true,
      severity: 'high',
    },
    {
      account: '0x4444444444444444444444444444444444444444',
      discordUsername: 'scalper_04',
      side: 'short',
      size: '85000000000000000000000',
      notionalAssets: '84014000000',
      marginAssets: '14000000000',
      entryPrice: '98120000',
      maxProfitAssets: '75000000000',
      maxProfitShareOfLiabilityBps: 765,
      maxProfitShareOfSideBps: 794,
      unrealizedPnlAssets: '4600000000',
      closePreviewValid: true,
      closePreviewInvalidReason: null,
      freshTraderPayoutAssets: '4400000000',
      immediatePayoutAssets: '4400000000',
      deferredPayoutAssets: '0',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      effectiveAssetsAfterClose: '1010600000000',
      maxLiabilityAfterClose: '980000000000',
      headroomAfterCloseAssets: '30600000000',
      headroomDeltaAssets: '-4400000000',
      headroomConsumedAssets: '4400000000',
      shareOfHeadroomConsumedBps: 1257,
      liquidatableNow: false,
      liquidationTriggersDegradedMode: false,
      liquidationPostOpDegradedMode: false,
      liquidationHeadroomAfterAssets: '35000000000',
      liquidationFreshPayoutAssets: '0',
      actionType: 'close',
      stressChecks: [],
      triggersAtStress1Pct: false,
      triggersAtStress2Pct: false,
      resolvesDegradedMode: false,
      isLiabilityAnchor: false,
      severity: 'medium',
    },
    {
      account: '0x5555555555555555555555555555555555555555',
      discordUsername: 'hedged_mm_desk',
      side: 'short',
      size: '620000000000000000000000',
      notionalAssets: '612808000000',
      marginAssets: '118000000000',
      entryPrice: '101280000',
      maxProfitAssets: '570000000000',
      maxProfitShareOfLiabilityBps: 5816,
      maxProfitShareOfSideBps: 5846,
      unrealizedPnlAssets: '-15128000000',
      closePreviewValid: true,
      closePreviewInvalidReason: null,
      freshTraderPayoutAssets: '0',
      immediatePayoutAssets: '0',
      deferredPayoutAssets: '0',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      effectiveAssetsAfterClose: '1030128000000',
      maxLiabilityAfterClose: '980000000000',
      headroomAfterCloseAssets: '50128000000',
      headroomDeltaAssets: '15128000000',
      headroomConsumedAssets: '0',
      shareOfHeadroomConsumedBps: 0,
      liquidatableNow: false,
      liquidationTriggersDegradedMode: false,
      liquidationPostOpDegradedMode: false,
      liquidationHeadroomAfterAssets: '35000000000',
      liquidationFreshPayoutAssets: '0',
      actionType: 'close',
      stressChecks: [],
      triggersAtStress1Pct: false,
      triggersAtStress2Pct: false,
      resolvesDegradedMode: false,
      isLiabilityAnchor: true,
      severity: 'safe',
    },
    {
      account: '0x6666666666666666666666666666666666666666',
      discordUsername: 'treasury_arb',
      side: 'short',
      size: '380000000000000000000000',
      notionalAssets: '375592000000',
      marginAssets: '66000000000',
      entryPrice: '100750000',
      maxProfitAssets: '330000000000',
      maxProfitShareOfLiabilityBps: 3367,
      maxProfitShareOfSideBps: 3492,
      unrealizedPnlAssets: '-7258000000',
      closePreviewValid: true,
      closePreviewInvalidReason: null,
      freshTraderPayoutAssets: '0',
      immediatePayoutAssets: '0',
      deferredPayoutAssets: '0',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      effectiveAssetsAfterClose: '1022258000000',
      maxLiabilityAfterClose: '980000000000',
      headroomAfterCloseAssets: '42258000000',
      headroomDeltaAssets: '7258000000',
      headroomConsumedAssets: '0',
      shareOfHeadroomConsumedBps: 0,
      liquidatableNow: false,
      liquidationTriggersDegradedMode: false,
      liquidationPostOpDegradedMode: false,
      liquidationHeadroomAfterAssets: '35000000000',
      liquidationFreshPayoutAssets: '0',
      actionType: 'close',
      stressChecks: [],
      triggersAtStress1Pct: false,
      triggersAtStress2Pct: false,
      resolvesDegradedMode: false,
      isLiabilityAnchor: true,
      severity: 'safe',
    },
  ],
}

const SAMPLE_COLLECTIVE_RISK: LiquidityDegradedRiskResponse = {
  ...SAMPLE_LIVE_TRIGGER,
  pool: {
    ...SAMPLE_LIVE_TRIGGER.pool,
    effectiveSolvencyAssets: '1032000000000',
    headroomAssets: '52000000000', // +$52k headroom -> no single close triggers alone
    headroomPctOfLiabilityBps: 531,
  },
  summary: {
    ...SAMPLE_LIVE_TRIGGER.summary,
    singleTriggerCount: 0,
    closeTriggerCount: 0,
    nearTriggerCount: 2,
    stress1PctTriggerCount: 1,
    stress2PctTriggerCount: 1,
    collectiveHeadroomConsumedAssets: '78500000000',
    collectiveLongHeadroomConsumedAssets: '74100000000',
    collectiveShortHeadroomConsumedAssets: '4400000000',
    collectiveExceedsHeadroom: true,
    collectiveLongExceedsHeadroom: true,
    collectiveShortExceedsHeadroom: false,
    minClosesToExhaustHeadroom: 2,
    topExhaustionConsumedAssets: '61400000000',
  },
  positions: SAMPLE_LIVE_TRIGGER.positions.map((pos, idx) =>
    idx === 0
      ? {
          ...pos,
          freshTraderPayoutAssets: '30800000000',
          immediatePayoutAssets: '30800000000',
          closeTriggersDegradedMode: false,
          closePostOpDegradedMode: false,
          effectiveAssetsAfterClose: '1001200000000',
          headroomAfterCloseAssets: '21200000000',
          headroomDeltaAssets: '-30800000000',
          headroomConsumedAssets: '30800000000',
          shareOfHeadroomConsumedBps: 5923,
          severity: 'high',
        }
      : pos,
  ),
}

const SAMPLE_DEGRADED_RECOVERY: LiquidityDegradedRiskResponse = {
  ...SAMPLE_LIVE_TRIGGER,
  pool: {
    ...SAMPLE_LIVE_TRIGGER.pool,
    status: 'degraded',
    degradedMode: true,
    poolAssets: '971000000000',
    effectiveSolvencyAssets: '944000000000', // $944k < $980k L
    maxLiabilityAssets: '980000000000',
    headroomAssets: '-36000000000', // -$36k shortfall
    headroomPctOfLiabilityBps: -367,
    recapitalizationShortfallAssets: '36000000000',
    longMaxProfitAssets: '980000000000',
    shortMaxProfitAssets: '540000000000',
    liabilityFloorAssets: '540000000000',
  },
  summary: {
    ...SAMPLE_LIVE_TRIGGER.summary,
    totalOpenPositions: 4,
    singleTriggerCount: 0,
    closeTriggerCount: 0,
    liquidationTriggerCount: 0,
    nearTriggerCount: 0,
    stress1PctTriggerCount: 0,
    stress2PctTriggerCount: 0,
    clusterContributorCount: 1,
    anchorCount: 3,
    recoveryCandidateCount: 2,
    collectiveHeadroomConsumedAssets: '12400000000',
    collectiveLongHeadroomConsumedAssets: '12400000000',
    collectiveShortHeadroomConsumedAssets: '0',
    collectiveExceedsHeadroom: false,
    collectiveLongExceedsHeadroom: false,
    collectiveShortExceedsHeadroom: false,
    minClosesToExhaustHeadroom: null,
    topExhaustionConsumedAssets: '0',
    scannedLongMaxProfitAssets: '980000000000',
    scannedShortMaxProfitAssets: '540000000000',
  },
  positions: [
    {
      ...SAMPLE_LIVE_TRIGGER.positions[0],
      discordUsername: 'anchor_long_1',
      maxProfitAssets: '520000000000',
      maxProfitShareOfLiabilityBps: 5306,
      maxProfitShareOfSideBps: 5306,
      unrealizedPnlAssets: '-18500000000',
      freshTraderPayoutAssets: '0',
      immediatePayoutAssets: '0',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      effectiveAssetsAfterClose: '962500000000',
      maxLiabilityAfterClose: '540000000000', // Dropping 520k off LONG moves L to SHORT ($540k) -> E >= L!
      headroomAfterCloseAssets: '422500000000',
      headroomDeltaAssets: '458500000000',
      headroomConsumedAssets: '0',
      shareOfHeadroomConsumedBps: 0,
      resolvesDegradedMode: true,
      isLiabilityAnchor: true,
      severity: 'safe',
    },
    {
      ...SAMPLE_LIVE_TRIGGER.positions[1],
      discordUsername: 'anchor_long_2',
      maxProfitAssets: '320000000000',
      maxProfitShareOfLiabilityBps: 3265,
      maxProfitShareOfSideBps: 3265,
      unrealizedPnlAssets: '-6400000000',
      freshTraderPayoutAssets: '0',
      immediatePayoutAssets: '0',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      effectiveAssetsAfterClose: '950400000000',
      maxLiabilityAfterClose: '660000000000',
      headroomAfterCloseAssets: '290400000000',
      headroomDeltaAssets: '326400000000',
      headroomConsumedAssets: '0',
      shareOfHeadroomConsumedBps: 0,
      resolvesDegradedMode: true,
      isLiabilityAnchor: true,
      severity: 'safe',
    },
    {
      ...SAMPLE_LIVE_TRIGGER.positions[4],
      discordUsername: 'hedged_mm_desk',
      maxProfitAssets: '540000000000',
      maxProfitShareOfLiabilityBps: 5510,
      maxProfitShareOfSideBps: 10000,
      unrealizedPnlAssets: '-15128000000',
      freshTraderPayoutAssets: '0',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: true,
      effectiveAssetsAfterClose: '959128000000',
      maxLiabilityAfterClose: '980000000000',
      headroomAfterCloseAssets: '-20872000000',
      headroomDeltaAssets: '15128000000',
      headroomConsumedAssets: '0',
      shareOfHeadroomConsumedBps: 0,
      resolvesDegradedMode: false,
      isLiabilityAnchor: true,
      severity: 'safe',
    },
    {
      ...SAMPLE_LIVE_TRIGGER.positions[2],
      discordUsername: 'winning_long_drainer',
      maxProfitAssets: '140000000000',
      maxProfitShareOfLiabilityBps: 1429,
      maxProfitShareOfSideBps: 1429,
      unrealizedPnlAssets: '12400000000',
      freshTraderPayoutAssets: '12400000000',
      immediatePayoutAssets: '8000000000',
      deferredPayoutAssets: '4400000000',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: true,
      effectiveAssetsAfterClose: '931600000000',
      maxLiabilityAfterClose: '980000000000',
      headroomAfterCloseAssets: '-48400000000',
      headroomDeltaAssets: '-12400000000',
      headroomConsumedAssets: '12400000000',
      shareOfHeadroomConsumedBps: 10000,
      resolvesDegradedMode: false,
      isLiabilityAnchor: true,
      severity: 'critical',
    },
  ],
}

const SAMPLE_HEALTHY_EMPTY_TRIGGERS: LiquidityDegradedRiskResponse = {
  ...SAMPLE_LIVE_TRIGGER,
  candidateAccountsScanned: 14,
  stressPassEvaluated: 14,
  pool: {
    ...SAMPLE_LIVE_TRIGGER.pool,
    status: 'healthy',
    degradedMode: false,
    poolAssets: '440980000000000', // $440.98M
    effectiveSolvencyAssets: '440980000000000',
    maxLiabilityAssets: '12608000000000', // $12.61M
    totalTraderClaimsAssets: '0',
    withdrawalReservedAssets: '12640000000000',
    freeAssets: '428340000000000',
    settlementBufferBps: 25,
    settlementBufferAssets: '31520000000',
    headroomAssets: '428372000000000',
    headroomPctOfLiabilityBps: 339762,
    recapitalizationShortfallAssets: '0',
    longMaxProfitAssets: '6486000000000',
    shortMaxProfitAssets: '12608000000000',
    liabilityFloorAssets: '6486000000000',
    dominantSide: 'short',
    livePrice: '93470471',
    lastMarkPrice: '93471932',
    markDriftBps: -1,
  },
  summary: {
    totalOpenPositions: 14,
    singleTriggerCount: 0,
    closeTriggerCount: 0,
    liquidationTriggerCount: 0,
    nearTriggerCount: 0,
    stress1PctTriggerCount: 0,
    stress2PctTriggerCount: 0,
    clusterContributorCount: 6,
    anchorCount: 4,
    recoveryCandidateCount: 0,
    collectiveHeadroomConsumedAssets: '33700000000',
    collectiveLongHeadroomConsumedAssets: '33700000000',
    collectiveShortHeadroomConsumedAssets: '0',
    collectiveLongContributorCount: 6,
    collectiveShortContributorCount: 0,
    collectiveExceedsHeadroom: false,
    collectiveLongExceedsHeadroom: false,
    collectiveShortExceedsHeadroom: false,
    minClosesToExhaustHeadroom: null,
    topExhaustionConsumedAssets: '0',
    scannedLongMaxProfitAssets: '6486000000000',
    scannedShortMaxProfitAssets: '12608000000000',
    longLiabilityCoverageBps: 10000,
    shortLiabilityCoverageBps: 10000,
    completeLiabilityCoverage: true,
  },
  positions: Array.from({ length: 14 }, (_, idx) => {
    const isLong = idx % 2 === 0
    const maxProfit = (1_900_000 - idx * 90_000) * 1_000_000
    return {
      ...SAMPLE_LIVE_TRIGGER.positions[4],
      account: `0x${String(idx + 1).padStart(40, '0')}`,
      discordUsername: idx < 6 ? `desk_account_${String(idx + 1).padStart(2, '0')}` : null,
      side: isLong ? ('long' as const) : ('short' as const),
      marginAssets: String((95_000 - idx * 4_000) * 1_000_000),
      maxProfitAssets: String(maxProfit),
      maxProfitShareOfLiabilityBps: Math.round((maxProfit * 10_000) / 12_608_000_000_000),
      maxProfitShareOfSideBps: Math.round(
        (maxProfit * 10_000) / (isLong ? 6_486_000_000_000 : 12_608_000_000_000),
      ),
      unrealizedPnlAssets: isLong ? String((6_000 - idx * 400) * 1_000_000) : '-7200000000',
      freshTraderPayoutAssets: isLong ? String((5_600 - idx * 400) * 1_000_000) : '0',
      immediatePayoutAssets: isLong ? String((5_600 - idx * 400) * 1_000_000) : '0',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      headroomAfterCloseAssets: isLong ? '428366000000000' : '430100000000000',
      headroomDeltaAssets: isLong ? '-5600000000' : '1728000000000',
      headroomConsumedAssets: isLong ? '5600000000' : '0',
      shareOfHeadroomConsumedBps: 0,
      isLiabilityAnchor: idx < 4,
      severity: isLong ? ('medium' as const) : ('safe' as const),
    }
  }),
}

const meta: Meta = {
  title: 'Insights/Degraded Mode Risk Monitor',
  parameters: {
    layout: 'fullscreen',
    backgrounds: { default: 'dark' },
  },
}

export default meta

export const LiveTriggerAlert: StoryObj = {
  render: () => (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-10">
        <div className="mx-auto max-w-6xl">
          <DegradedModeRiskSection
            data={SAMPLE_LIVE_TRIGGER}
            isLoading={false}
            isError={false}
          />
        </div>
      </div>
    </MemoryRouter>
  ),
}

export const CollectiveClusterRisk: StoryObj = {
  render: () => (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-10">
        <div className="mx-auto max-w-6xl">
          <DegradedModeRiskSection
            data={SAMPLE_COLLECTIVE_RISK}
            isLoading={false}
            isError={false}
          />
        </div>
      </div>
    </MemoryRouter>
  ),
}

export const DegradedRecoveryMode: StoryObj = {
  render: () => (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-10">
        <div className="mx-auto max-w-6xl">
          <DegradedModeRiskSection
            data={SAMPLE_DEGRADED_RECOVERY}
            isLoading={false}
            isError={false}
          />
        </div>
      </div>
    </MemoryRouter>
  ),
}

export const HealthyEmptyTriggers: StoryObj = {
  render: () => (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-6 text-content-primary sm:p-10">
        <div className="mx-auto max-w-6xl">
          <DegradedModeRiskSection
            data={SAMPLE_HEALTHY_EMPTY_TRIGGERS}
            isLoading={false}
            isError={false}
          />
        </div>
      </div>
    </MemoryRouter>
  ),
}
