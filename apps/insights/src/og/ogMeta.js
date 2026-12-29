import { isMacroCardId } from '../macro/shareStories.ts';

const ADDRESS_RE = /^0x[0-9a-fA-F]{40}$/;
const TX_HASH_RE = /^0x[0-9a-fA-F]{64}$/;
const TRADE_ID_RE = /^0x[0-9a-fA-F]{64}:\d+$/;
const LOG_INDEX_RE = /^\d+$/;
const POSITION_ID_RE = /^[a-zA-Z0-9_:-]{1,100}$/;
const ORACLE_UPDATE_ID_RE = /^(?:latest|\d+)$/i;
const MACRO_SLUG_RE = /^[a-z0-9]+(?:-[a-z0-9]+)*$/;
const MACRO_REVISION_RE = /^\d+$/;

function decodePositionIdSegment(raw) {
  if (typeof raw !== 'string') return null;
  let decoded;
  try {
    decoded = decodeURIComponent(raw);
  } catch {
    return null;
  }
  return POSITION_ID_RE.test(decoded) ? decoded : null;
}

function shortAddr(address) {
  return `${address.slice(0, 6)}...${address.slice(-4)}`;
}

function escapeHtmlAttr(value) {
  return String(value ?? '')
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&#39;');
}

export function resolveRouteOgMeta(url, options = {}) {
  const origin = url.origin;
  const pathname = url.pathname;
  const canonicalUrl = `${origin}${pathname}`;
  const defaultImage = `${origin}/og/default.png`;
  const macroManifest = options?.macroManifest ?? null;

  if (pathname === '/macro' || pathname === '/macro/') {
    return {
      title: 'Macro Events — Plether Insights',
      description: 'Compare PLXY moves after economic releases and rate decisions. Explore forecast surprises, replay minute closes and follow the next event live.',
      imageUrl: `${origin}/og/macro.png`,
      imageAlt: 'Plether Macro — The USD Event Lab',
      canonicalUrl: `${origin}/macro`,
    };
  }

  if (pathname === '/macro/risk-scanner' || pathname === '/macro/risk-scanner/') {
    return {
      title: 'Macro Risk Scanner — Plether Insights',
      description: 'Compare adverse PLXY moves for long or short USD exposure across past releases. Choose a time window and threshold, then inspect each path.',
      imageUrl: `${origin}/og/macro.png`,
      imageAlt: 'Plether Macro release calendar',
      canonicalUrl: `${origin}/macro/risk-scanner`,
    };
  }

  if (pathname === '/macro/methodology' || pathname === '/macro/methodology/') {
    return {
      title: 'Macro Methodology — Plether Insights',
      description: 'Timeline alignment, basket normalization, sample exclusions, early excursion formulas, and correction rules for Plether Macro.',
      imageUrl: `${origin}/og/macro.png`,
      imageAlt: 'Plether Macro Methodology — Plether Insights',
      canonicalUrl: `${origin}/macro/methodology`,
    };
  }

const MACRO_SERIES_DEFAULT_TITLES = {
  nfp: { title: 'US Nonfarm Payrolls (NFP)', short: 'US Payrolls (NFP)' },
  cpi: { title: 'US Consumer Price Index (CPI)', short: 'US CPI' },
  ppi: { title: 'US Producer Price Index (PPI)', short: 'US PPI' },
  fomc: { title: 'Federal Reserve Rate Decision (FOMC)', short: 'FOMC' },
  ecb: { title: 'ECB Monetary Policy Decision', short: 'ECB' },
  boj: { title: 'Bank of Japan Policy Decision', short: 'BoJ' },
};

  const macroSlugMatch = pathname.match(/^\/macro\/([a-z0-9]+(?:-[a-z0-9]+)*)\/?$/);
  if (macroSlugMatch) {
    const slug = macroSlugMatch[1];
    if (Object.prototype.hasOwnProperty.call(MACRO_SERIES_DEFAULT_TITLES, slug)) {
      const cat = Array.isArray(macroManifest?.catalysts)
        ? macroManifest.catalysts.find((c) => c?.key === slug)
        : null;
      const defaults = MACRO_SERIES_DEFAULT_TITLES[slug];
      const titleName = cat?.title ?? defaults.title;
      return {
        title: `${titleName} — Plether Macro — Plether Insights`,
        description: cat?.seriesDefinition ?? `Historical PLXY reactions and upcoming release schedule for ${titleName}.`,
        imageUrl: `${origin}/og/macro/${slug}.png`,
        imageAlt: `${titleName} — Plether Macro USD Event Lab`,
        canonicalUrl: `${origin}/macro/${slug}`,
      };
    }

    const ev = Array.isArray(macroManifest?.events)
      ? macroManifest.events.find((item) => item?.slug === slug)
      : null;
    if (ev) {
      const cat = Array.isArray(macroManifest?.catalysts)
        ? macroManifest.catalysts.find((c) => c?.key === ev.catalyst)
        : null;
      const catTitle = cat?.shortTitle ?? MACRO_SERIES_DEFAULT_TITLES[ev.catalyst]?.short ?? String(ev.catalyst).toUpperCase();
      const rev = Number.isSafeInteger(ev.contentRevision) ? ev.contentRevision : 1;
      const dateStr = typeof ev.originalScheduledAt === 'string' ? ev.originalScheduledAt.slice(0, 10) : '';
      const card = url.searchParams.get('card');
      const variant = isMacroCardId(card) ? `?card=${card}` : '';
      const hasRecap = ev.activeWindowRevision !== null && ev.return15mPct !== null;
      const moveNote = hasRecap && !variant
        ? `PLXY 15m ${ev.return15mPct >= 0 ? '+' : '−'}${Math.abs(ev.return15mPct).toFixed(2)}%${ev.return60mPct != null ? `, 60m ${ev.return60mPct >= 0 ? '+' : '−'}${Math.abs(ev.return60mPct).toFixed(2)}%` : ''}. `
        : '';
      return {
        title: `${catTitle} (${dateStr || ev.referencePeriod}) — Plether Macro`,
        description: `${moveNote}Measured PLXY reaction path, historical surprise comparisons, and source evidence for ${catTitle} (${ev.referencePeriod}).`,
        imageUrl: `${origin}/og/macro/${ev.slug}/${String(rev)}.png${variant}`,
        imageAlt: `${catTitle} ${dateStr || ev.referencePeriod} Plether Macro event card`,
        canonicalUrl: `${origin}/macro/${ev.slug}${variant}`,
      };
    }

    return {
      title: 'Page Not Found — Plether Insights',
      description: 'The requested Plether Macro page could not be found.',
      imageUrl: defaultImage,
      imageAlt: 'Plether Insights — Page Not Found',
      canonicalUrl,
    };
  }

  const positionMatch = pathname.match(/^\/wallets\/(0x[0-9a-fA-F]{40})\/positions\/([a-zA-Z0-9_:%-]{1,100})\/?$/);
  if (positionMatch) {
    const posId = decodePositionIdSegment(positionMatch[2]);
    if (posId) {
      const addr = positionMatch[1].toLowerCase();
      const label = shortAddr(addr);
      const encodedPosId = encodeURIComponent(posId);
      return {
        title: `Position Lifecycle ${posId} · ${label} — Plether Insights`,
        description: `Full on-chain perpetual position lifecycle from open to close, MFE/MAE excursion profile, leverage history, and liquidation proximity for ${label}.`,
        imageUrl: `${origin}/og/position/${addr}/${encodedPosId}.png`,
        imageAlt: `Plether Insights position lifecycle card for ${label}`,
        canonicalUrl: `${origin}/wallets/${addr}/positions/${encodedPosId}`,
      };
    }
  }

  const walletMatch = pathname.match(/^\/wallets\/(0x[0-9a-fA-F]{40})\/?$/);
  if (walletMatch) {
    const addr = walletMatch[1].toLowerCase();
    const label = shortAddr(addr);
    const tradeParam = url.searchParams.get('trade');
    const cardParam = url.searchParams.get('card');

    if (tradeParam && TRADE_ID_RE.test(tradeParam)) {
      const encodedTrade = encodeURIComponent(tradeParam);
      return {
        title: `Closed Position PnL · ${label} — Plether Insights`,
        description: `Verified on-chain perpetual trade receipt and realized PnL for ${label} on Plether Insights.`,
        imageUrl: `${origin}/og/wallet/${addr}.png?trade=${encodedTrade}`,
        imageAlt: `Plether Insights closed position PnL card for ${label}`,
        canonicalUrl: `${origin}/wallets/${addr}?trade=${encodedTrade}`,
      };
    }

    if (cardParam === 'position') {
      return {
        title: `Live Perps Position · ${label} — Plether Insights`,
        description: `Live on-chain perpetual position, unrealized PnL, and margin health for ${label} on Plether Insights.`,
        imageUrl: `${origin}/og/wallet/${addr}.png?card=position`,
        imageAlt: `Plether Insights live perpetual position card for ${label}`,
        canonicalUrl: `${origin}/wallets/${addr}?card=position`,
      };
    }

    return {
      title: `Trading Account ${label} — Plether Insights`,
      description: `Verified on-chain realized PnL, balance history, executions, and LP activity for ${label} on Plether Insights.`,
      imageUrl: `${origin}/og/wallet/${addr}.png`,
      imageAlt: `Plether Insights trading account summary card for ${label}`,
      canonicalUrl: `${origin}/wallets/${addr}`,
    };
  }

  const txMatch = pathname.match(/^\/tx\/(0x[0-9a-fA-F]{64})\/?$/);
  if (txMatch && TX_HASH_RE.test(txMatch[1])) {
    const hash = txMatch[1].toLowerCase();
    const label = shortAddr(hash);
    const logParam = url.searchParams.get('log');
    const validLog = logParam && LOG_INDEX_RE.test(logParam) ? logParam : null;
    const canonicalTxUrl = validLog
      ? `${origin}/tx/${hash}?log=${validLog}`
      : `${origin}/tx/${hash}`;
    const imageUrl = validLog
      ? `${origin}/og/tx/${hash}.png?log=${validLog}`
      : `${origin}/og/tx/${hash}.png`;
    return {
      title: `Transaction ${label} — Plether Insights`,
      description: `Verified on-chain execution receipt, fee & VPI breakdown, and settlement reconciliation for transaction ${label} on Plether Insights.`,
      imageUrl,
      imageAlt: `Plether Insights transaction receipt for ${label}`,
      canonicalUrl: canonicalTxUrl,
    };
  }

  const divWalletMatch = pathname.match(/^\/divisions\/wallets\/(0x[0-9a-fA-F]{40})\/?$/);
  if (divWalletMatch) {
    const addr = divWalletMatch[1].toLowerCase();
    const label = shortAddr(addr);
    return {
      title: `Plether Divisions · ${label} — Plether Insights`,
      description: `Weekly Plether Divisions standing, verified return, and tier badge for ${label} on Plether Insights.`,
      imageUrl: `${origin}/og/divisions/${addr}.png`,
      imageAlt: `Plether Divisions standing card for ${label}`,
      canonicalUrl: `${origin}/divisions/wallets/${addr}`,
    };
  }

  const epochMatch = pathname.match(/^\/liquidity\/epochs\/(\d+)\/?$/);
  if (epochMatch) {
    const epochNum = epochMatch[1];
    return {
      title: `LP Epoch #${epochNum} — Plether Insights`,
      description: `LP epoch #${epochNum} settlement transactions, Senior & Junior vault snapshots, decoded SettlementMonitorLens bitmasks, and return attribution audit.`,
      imageUrl: defaultImage,
      imageAlt: `Plether Insights — LP Epoch #${epochNum}`,
      canonicalUrl: `${origin}/liquidity/epochs/${epochNum}`,
    };
  }

  if (pathname === '/liquidity' || pathname.startsWith('/liquidity/')) {
    return {
      title: 'LP Pool Efficiency, Settlements & Forensics — Plether Insights',
      description: 'Live LP pool capital efficiency (Vol/Pool turnover), Open Interest utilization, Senior & Junior vault snapshots, and epoch settlement forensics.',
      imageUrl: `${origin}/og/liquidity.png`,
      imageAlt: 'Plether Insights — LP Pool Capital Efficiency & Forensics',
      canonicalUrl,
    };
  }

  if (pathname === '/sandbox' || pathname === '/sandbox/') {
    return {
      title: 'FX Sandbox — Plether Insights',
      description: 'See how exchange rates affect your spending and sales to overseas customers. Compare outcomes with and without a PLXY hedge.',
      imageUrl: defaultImage,
      imageAlt: 'Plether Insights',
      canonicalUrl: `${origin}/sandbox`,
    };
  }

  if (pathname === '/execution' || pathname.startsWith('/execution/')) {
    return {
      title: 'Execution Quality & Trade Feed — Plether Insights',
      description: 'Order fill reliability, keeper execution latency percentiles, TP/SL protection metrics, and verified trade receipts.',
      imageUrl: `${origin}/og/execution.png`,
      imageAlt: 'Plether Insights — Protocol Trading Summary & Execution Quality',
      canonicalUrl,
    };
  }

  const oracleUpdateMatch = pathname.match(/^\/oracle\/updates\/(latest|\d+)\/?$/i);
  if (oracleUpdateMatch) {
    const updateId = oracleUpdateMatch[1].toLowerCase();
    const label = updateId === 'latest' ? 'Latest Update' : `Update #${updateId}`;
    return {
      title: `Oracle Price ${label} — Plether Insights`,
      description: `Detailed 6-currency Pyth FX basket weights, effective value share pie chart, admission guard verification, and settled orders for oracle price ${label.toLowerCase()}.`,
      imageUrl: `${origin}/og/oracle/${updateId}.png`,
      imageAlt: `Plether Insights — Oracle Price ${label}`,
      canonicalUrl: `${origin}/oracle/updates/${updateId}`,
    };
  }

  if (pathname === '/oracle' || pathname.startsWith('/oracle/')) {
    return {
      title: 'Oracle Admission & Value-Guard Health — Plether Insights',
      description: 'Chronological Pyth FX basket update blocks, value-rejection guardrails, 6-feed confidence ratios, and PletherOracle regime status.',
      imageUrl: `${origin}/og/oracle.png`,
      imageAlt: 'Plether Insights — Oracle Admission & Value-Guard Health',
      canonicalUrl,
    };
  }

  const keeperMatch = pathname.match(/^\/keepers\/(0x[0-9a-fA-F]{40})\/?$/);
  if (keeperMatch) {
    const addr = keeperMatch[1].toLowerCase();
    const label = shortAddr(addr);
    return {
      title: `Keeper ${label} — Plether Insights`,
      description: `Live on-chain execution share, latency distribution, ETH runway, bounties earned, and recent transactions for permissionless keeper ${label} on Plether Insights.`,
      imageUrl: defaultImage,
      imageAlt: `Plether Insights — Permissionless Keeper ${label}`,
      canonicalUrl: `${origin}/keepers/${addr}`,
    };
  }

  if (pathname === '/keepers' || pathname.startsWith('/keepers/')) {
    return {
      title: 'Permissionless Keepers — Plether Insights',
      description: 'Live activity, latency, ETH balances, and bounties across every permissionless keeper executing Plether Perps.',
      imageUrl: defaultImage,
      imageAlt: 'Plether Insights — Permissionless Keepers',
      canonicalUrl,
    };
  }

  if (pathname === '/sponsored' || pathname.startsWith('/sponsored/')) {
    return {
      title: 'Sponsored Transactions & Paymaster Health — Plether Insights',
      description: 'Live ERC-4337 Paymaster EntryPoint deposit runway, issuance kill-switch, budget caps, AA reconciler lag, Alto bundler readiness, and UserOperations.',
      imageUrl: defaultImage,
      imageAlt: 'Plether Insights — Sponsored Transactions & Paymaster Health',
      canonicalUrl,
    };
  }

  if (pathname === '/treasury' || pathname.startsWith('/treasury/')) {
    return {
      title: 'Treasury Wallet & Protocol Profit — Plether Insights',
      description: 'Live on-chain Plether protocol treasury holdings, execution fee revenue curves, LP maintenance fee policy, subsidy costs, and treasury cash flows.',
      imageUrl: defaultImage,
      imageAlt: 'Plether Insights — Treasury Wallet & Protocol Profit',
      canonicalUrl,
    };
  }

  const contractMatch = pathname.match(/^\/protocol\/contracts\/([a-zA-Z0-9_-]{1,80})\/?$/);
  if (contractMatch) {
    const id = contractMatch[1];
    const label = ADDRESS_RE.test(id) ? shortAddr(id.toLowerCase()) : id;
    return {
      title: `Smart Contract ${label} — Plether Insights`,
      description: `Live on-chain state, verified bytecode hash, read methods, dry-run write simulator, calldata builder, and events for ${label} on Plether Insights.`,
      imageUrl: defaultImage,
      imageAlt: `Plether Insights — Smart Contract ${label}`,
      canonicalUrl: `${origin}/protocol/contracts/${encodeURIComponent(id)}`,
    };
  }

  if (pathname === '/protocol' || pathname.startsWith('/protocol/')) {
    return {
      title: 'Protocol Contracts & Parameters — Plether Insights',
      description: 'Live on-chain bytecode hash verification, economic risk parameters vs. release defaults, and emergency pause controls for Plether Perpetuals.',
      imageUrl: defaultImage,
      imageAlt: 'Plether Insights — Protocol Contracts & Parameters',
      canonicalUrl,
    };
  }

  if (pathname === '/infra' || pathname.startsWith('/infra/')) {
    return {
      title: 'AWS Infrastructure & Action Readiness — Plether Insights',
      description: 'Live AWS ECS, RDS PostgreSQL, Arbitrum Nitro EC2 node, Alto bundler, Pyth oracle, and keeper health translated into user action readiness.',
      imageUrl: defaultImage,
      imageAlt: 'Plether Insights — AWS Infrastructure & Action Readiness',
      canonicalUrl,
    };
  }

  if (pathname === '/referrals' || pathname.startsWith('/referrals/')) {
    return {
      title: 'Plether Referrals — Silver+ Affiliates & Verified Connections',
      description: 'Generate Silver-division affiliate links across plether.com and inspect verified referral connections on Plether Insights.',
      imageUrl: defaultImage,
      imageAlt: 'Plether Referrals — Silver+ Affiliates & Verified Connections',
      canonicalUrl,
    };
  }

  if (
    pathname === '/divisions' ||
    pathname.startsWith('/divisions/') ||
    pathname === '/results' ||
    pathname === '/methodology' ||
    pathname === '/register' ||
    pathname.startsWith('/archive/')
  ) {
    return {
      title: 'Plether Divisions — Weekly Perps Competition',
      description: 'Verified weekly perpetuals rankings, official division badges, and on-chain performance on Plether Insights.',
      imageUrl: defaultImage,
      imageAlt: 'Plether Divisions — Weekly Perps Competition',
      canonicalUrl,
    };
  }

  return {
    title: 'Plether Insights — Protocol, Trader & LP Analytics',
    description: 'Real-time Perps execution reliability, LP settlement engine audit, public Trading Account inspector, and Plether Divisions.',
    imageUrl: defaultImage,
    imageAlt: 'Plether Insights — Protocol, Trader & LP Analytics',
    canonicalUrl,
  };
}

export function parseOgImageRoute(pathname) {
  if (pathname === '/og/macro.png') {
    return { kind: 'macro_hub' };
  }
  const macroSeriesMatch = pathname.match(/^\/og\/macro\/(nfp|cpi|ppi|fomc|ecb|boj)\.png$/);
  if (macroSeriesMatch) {
    return { kind: 'macro_series', catalyst: macroSeriesMatch[1] };
  }
  const macroEventMatch = pathname.match(/^\/og\/macro\/([a-z0-9]+(?:-[a-z0-9]+)*)\/(\d+)\.png$/);
  if (
    macroEventMatch &&
    MACRO_SLUG_RE.test(macroEventMatch[1]) &&
    MACRO_REVISION_RE.test(macroEventMatch[2])
  ) {
    return {
      kind: 'macro_event',
      slug: macroEventMatch[1],
      revision: Number(macroEventMatch[2]),
    };
  }
  if (pathname === '/og/liquidity.png') {
    return { kind: 'liquidity' };
  }
  if (pathname === '/og/execution.png') {
    return { kind: 'execution' };
  }
  if (pathname === '/og/oracle.png') {
    return { kind: 'oracle', updateId: null };
  }
  const oracleUpdateMatch = pathname.match(/^\/og\/oracle\/(latest|\d+)\.png$/i);
  if (oracleUpdateMatch && ORACLE_UPDATE_ID_RE.test(oracleUpdateMatch[1])) {
    return { kind: 'oracle', updateId: oracleUpdateMatch[1].toLowerCase() };
  }
  const positionMatch = pathname.match(/^\/og\/position\/(0x[0-9a-fA-F]{40})\/([a-zA-Z0-9_:%-]{1,100})\.png$/);
  if (positionMatch && ADDRESS_RE.test(positionMatch[1])) {
    const positionId = decodePositionIdSegment(positionMatch[2]);
    if (positionId) {
      return {
        kind: 'position_lifecycle',
        account: positionMatch[1].toLowerCase(),
        positionId,
      };
    }
  }
  const txMatch = pathname.match(/^\/og\/tx\/(0x[0-9a-fA-F]{64})\.png$/);
  if (txMatch && TX_HASH_RE.test(txMatch[1])) {
    return { kind: 'tx', txHash: txMatch[1].toLowerCase() };
  }
  const walletMatch = pathname.match(/^\/og\/wallet\/(0x[0-9a-fA-F]{40})\.png$/);
  if (walletMatch && ADDRESS_RE.test(walletMatch[1])) {
    return { kind: 'wallet', account: walletMatch[1].toLowerCase() };
  }
  const divMatch = pathname.match(/^\/og\/divisions\/(0x[0-9a-fA-F]{40})\.png$/);
  if (divMatch && ADDRESS_RE.test(divMatch[1])) {
    return { kind: 'divisions', account: divMatch[1].toLowerCase() };
  }
  return null;
}

export function isValidTradeIdParam(value) {
  return typeof value === 'string' && TRADE_ID_RE.test(value);
}

export function isValidLogIndexParam(value) {
  return typeof value === 'string' && LOG_INDEX_RE.test(value);
}

export function rewriteHtmlOgTags(html, meta) {
  if (typeof html !== 'string' || !html.includes('</head>')) return html;

  // Strip existing OG / Twitter / description / title tags we replace so crawlers never see duplicates.
  const stripped = html
    .replace(/<title>[^<]*<\/title>\s*/gi, '')
    .replace(/<meta\s+(?:name|property)=["'](?:description|og:title|og:description|og:type|og:url|og:image|og:image:width|og:image:height|og:image:type|og:image:alt|twitter:card|twitter:title|twitter:description|twitter:image|twitter:image:alt)["'][^>]*>\s*/gi, '');

  const t = escapeHtmlAttr(meta.title);
  const d = escapeHtmlAttr(meta.description);
  const u = escapeHtmlAttr(meta.canonicalUrl);
  const img = escapeHtmlAttr(meta.imageUrl);
  const alt = escapeHtmlAttr(meta.imageAlt || meta.title);

  const injected = [
    `    <title>${t}</title>`,
    `    <meta name="description" content="${d}" />`,
    `    <meta property="og:title" content="${t}" />`,
    `    <meta property="og:description" content="${d}" />`,
    `    <meta property="og:type" content="website" />`,
    `    <meta property="og:url" content="${u}" />`,
    `    <meta property="og:image" content="${img}" />`,
    `    <meta property="og:image:type" content="image/png" />`,
    `    <meta property="og:image:width" content="1200" />`,
    `    <meta property="og:image:height" content="630" />`,
    `    <meta property="og:image:alt" content="${alt}" />`,
    `    <meta name="twitter:card" content="summary_large_image" />`,
    `    <meta name="twitter:title" content="${t}" />`,
    `    <meta name="twitter:description" content="${d}" />`,
    `    <meta name="twitter:image" content="${img}" />`,
    `    <meta name="twitter:image:alt" content="${alt}" />`,
  ].join('\n');

  return stripped.replace('</head>', `${injected}\n  </head>`);
}
