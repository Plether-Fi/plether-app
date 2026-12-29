// The Worker, CLI and browser render exactly the same serializable card data.
// The Worker additionally accepts API envelopes and older Macro publications.
import { buildMacroEventViewModel } from '../macro/viewModel.ts';
import { macroShareOptions, sessionSchedule } from '../macro/shareStories.ts';
import { rankSeries } from '../macro/desk/analysis.ts';
import { readRisk } from '../macro/desk/selection.ts';
import { cardSvg, cardText } from '../share/render.ts';
import { utc } from '../share/frame.ts';
import { liveDivision, publishedDivision, resultsCard } from '../share/divisions.ts';
import { accountCard, lifecycleCard, positionCard, transactionCard, walletFill } from '../share/receipts.ts';
import { liquidityCard, oracleCard, oracleUpdateCard, protocolCards, tradingCard } from '../share/markets.ts';

export const OG_CARD_WIDTH = 1200;
export const OG_CARD_HEIGHT = 630;

const overview = {
  kind: 'summary', section: 'Insights', title: 'Plether Perps',
  value: 'On-chain analytics', caption: 'Trading accounts, execution and liquidity',
};

export function buildDefaultOgSvg(style) {
  return cardSvg(overview, '', style);
}

export function buildOgCardSvg(data, style) {
  return cardSvg(data ?? overview, '', style);
}

export function ogCardText(data) {
  return cardText(data ?? overview);
}

export function unavailableCard(subject, caption = 'This selection is no longer available') {
  return { kind: 'summary', section: 'Insights', title: subject, value: 'Unavailable', caption };
}

function unwrap(payload) {
  return payload && Object.hasOwn(payload, 'data') ? payload.data : payload;
}

function publicationOf(data) {
  return data && Object.hasOwn(data, 'publication') ? data.publication : data;
}

export function selectWalletOgCardData(payload, { tradeId = null, cardMode = null } = {}) {
  const wallet = unwrap(payload);
  if (!wallet || typeof wallet.account !== 'string') return null;
  if (tradeId) return walletFill(wallet, tradeId);
  return cardMode === 'position' ? positionCard(wallet) : accountCard(wallet);
}

export function selectDivisionOgCardData(account, livePayload, publishedPayload, contextPayload, { card, week } = {}) {
  const context = unwrap(contextPayload);
  const chainId = context?.network?.chainId ?? contextPayload?.meta?.chainId ?? livePayload?.meta?.chainId ?? publishedPayload?.meta?.chainId;
  const wallet = { ...context, network: { ...context?.network, chainId } };
  if (card !== 'published') {
    const live = liveDivision(account, unwrap(livePayload), wallet);
    if (card === 'live' || live) return week && live?.weekStart !== week ? null : live;
  }
  const published = unwrap(publishedPayload);
  return publishedDivision(account, publicationOf(published), wallet, week);
}

export function selectResultsOgCardData(payload, week) {
  const data = unwrap(payload);
  return resultsCard(publicationOf(data), week);
}

export function selectLiquidityEfficiencyOgCardData(payload, view) {
  return liquidityCard(unwrap(payload), view);
}

export function selectTradingSummaryOgCardData(quality, efficiency, window) {
  return tradingCard(unwrap(quality), unwrap(efficiency), window);
}

export function selectPositionLifecycleOgCardData(payload) {
  return lifecycleCard(unwrap(payload));
}

export function selectTxOgCardData(payload, { logIndex = null } = {}) {
  return transactionCard(unwrap(payload), logIndex);
}

export function selectOracleHealthOgCardData(payload, view) {
  return oracleCard(unwrap(payload), view);
}

export function selectOracleUpdateOgCardData(payload) {
  return oracleUpdateCard(unwrap(payload));
}

export function selectProtocolOgCardData(payload, key, block) {
  const manifest = unwrap(payload);
  if (String(manifest?.verifiedAtBlock) !== block) return null;
  return protocolCards(manifest).find(card => card.parameterKey === key) ?? null;
}

function schedule(manifest, key, origin) {
  const when = event => Date.parse(event.effectiveAt ?? event.sessionWindow?.startAt);
  const next = manifest.events
    .filter(event => (!key || event.catalyst === key) && event.schedulingStatus === 'scheduled' && Number.isFinite(when(event)))
    .sort((a, b) => when(a) - when(b))[0];
  const catalyst = manifest.catalysts.find(cat => cat.key === (key ?? next?.catalyst));
  if (key && !catalyst) return null;
  const subject = catalyst?.shortTitle ?? catalyst?.title ?? 'Macro events';
  if (!next) return { kind: 'summary', section: 'Macro', title: subject, value: 'Calendar', caption: 'No upcoming time confirmed' };
  const title = key ? subject : 'Next release · ' + subject;
  const session = sessionSchedule(next, title);
  const story = session ? {
    ...session, text: [title, utc(next.sessionWindow.startAt)?.date, session.leftLabel + ' ' + session.leftValue,
      session.rightLabel + ' ' + session.rightValue].join(' · '),
  } : undefined;
  return {
    kind: 'macro_matrix', scheduleOnly: true, catalystTitle: title, story,
    effectiveAt: next.effectiveAt, sessionWindow: next.sessionWindow,
    networkName: manifest.network === 'sepolia' ? 'Arbitrum Sepolia' : 'Arbitrum One',
    canonicalUrl: origin + '/macro' + (key ? '/' + key : ''),
  };
}

export function selectMacroHubOgCardData(manifest, origin = 'https://insights.plether.com') {
  return manifest && schedule(manifest, null, origin);
}

export function selectMacroSeriesOgCardData(manifest, key, origin = 'https://insights.plether.com') {
  return manifest && schedule(manifest, key, origin);
}

export function selectScannerOgCardData(snapshots, params) {
  const settings = readRisk(params);
  const ranked = rankSeries(snapshots, settings);
  const key = params.get('series');
  const result = key ? ranked.find(row => row.catalyst.key === key || (key === 'gdp' && row.paired)) : ranked[0];
  if (!result) return unavailableCard('Macro risk scanner', 'No complete paths for this selection');
  const { side, start, end, limit } = settings;
  const name = result.catalyst.shortTitle ?? result.catalyst.title;
  const stamp = `${start ? '+' + start : 'Pre'} to +${end} min`;
  return {
    kind: 'summary', section: 'Macro', title: `${name} · ${side} USD`, stamp,
    value: `${result.hits} of ${result.observations.length}`,
    caption: `PLXY ${side === 'long' ? 'fell' : 'rose'} ${limit.toFixed(2)}% or more at a minute close`,
  };
}

export function selectMacroEventOgCardData(eventSnapshot, origin = 'https://insights.plether.com', cardId) {
  if (!eventSnapshot?.event || !eventSnapshot?.catalyst) return null;
  const { event, catalyst, archivedMetrics, cohort } = eventSnapshot;
  const networkName = eventSnapshot.network === 'sepolia' ? 'Arbitrum Sepolia' : 'Arbitrum One';
  // Cached link previews are pinned to the publication. Never fetch live prices
  // or take a number supplied by the requester.
  if (Array.isArray(eventSnapshot.peers) && Array.isArray(cohort?.scenarios) && event.values) {
    const vm = buildMacroEventViewModel({ snapshot: eventSnapshot, nowMs: Date.parse(eventSnapshot.asOf) });
    const options = macroShareOptions(vm, eventSnapshot, networkName, origin, cardId);
    const selected = options.find(card => card.id === cardId) ?? options[0];
    if (selected) return selected.data;
  }
  const details = {
    slug: event.slug,
    catalystKey: catalyst.key,
    catalystTitle: catalyst.title,
    referencePeriodLabel: event.referencePeriod,
    effectiveAt: event.effectiveAt,
    schedulingStatus: event.schedulingStatus,
    contentRevision: event.contentRevision,
    networkName,
    canonicalUrl: `${origin}/macro/${event.slug}`,
  };
  // Older publishers sent a minimal snapshot with no comparison set.
  for (const horizon of ['90m', '60m', '15m']) {
    const checkpoint = archivedMetrics?.[`return${horizon}`];
    if (checkpoint?.complete && Number.isFinite(checkpoint.returnPct)) {
      return {
        ...details,
        kind: 'macro_recap',
        horizon,
        priceOnly: event.values?.firstActual == null,
        returnPct: checkpoint.returnPct,
      };
    }
  }

  return {
    ...details,
    kind: 'macro_matrix',
    medianAbs15mPct: cohort?.medianAbs15mPct,
    eligiblePriceCount: cohort?.eligiblePriceCount,
    sessionWindow: event.sessionWindow,
  };
}
