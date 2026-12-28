/**
 * Pure SVG renderer for Plether Macro social cards (macro_matrix & macro_recap)
 * and static/dynamic Open Graph cards.
 *
 * Shared across:
 *  - src/utils/shareCard.ts (browser 2400x1260 export via canvas 2x)
 *  - scripts/render-macro-card.mjs (`npm run macro:card` 2400x1260 PNG via resvg)
 *  - src/og/ogCardSvg.js (Worker 1200x630 OG PNG via resvg)
 *
 * Zero DOM/Node dependencies so numbers and layout are byte-identical across surfaces.
 */

export const MACRO_CARD_WIDTH = 1200;
export const MACRO_CARD_HEIGHT = 630;

const SANS_FONT = 'Uncut Sans, -apple-system, BlinkMacSystemFont, sans-serif';
const MONO_FONT = 'JetBrains Mono, ui-monospace, SFMono-Regular, Menlo, monospace';

export function escapeXml(value) {
  return String(value ?? '')
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&apos;');
}

function formatUtcCardStamp(iso) {
  if (!iso) return 'TBA';
  const date = new Date(iso);
  if (Number.isNaN(date.getTime())) return 'TBA';
  const months = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  const day = String(date.getUTCDate()).padStart(2, '0');
  const mon = months[date.getUTCMonth()];
  const year = String(date.getUTCFullYear());
  const hh = String(date.getUTCHours()).padStart(2, '0');
  const mm = String(date.getUTCMinutes()).padStart(2, '0');
  return `${day} ${mon} ${year}, ${hh}:${mm} UTC`;
}

function formatUtcShortDate(iso) {
  if (!iso) return '';
  const date = new Date(iso);
  if (Number.isNaN(date.getTime())) return '';
  const months = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  const day = String(date.getUTCDate()).padStart(2, '0');
  const mon = months[date.getUTCMonth()];
  const year = String(date.getUTCFullYear());
  return `${day} ${mon} ${year}`;
}

function formatCardFooterRight(canonicalUrl, networkName) {
  const cleanUrl = String(canonicalUrl || 'insights.plether.com/macro').replace(/^https?:\/\//, '');
  if (typeof networkName === 'string' && /sepolia|testnet/i.test(networkName)) {
    return `${cleanUrl} · Sepolia`;
  }
  return cleanUrl;
}

const COMPACT_CARD_LEVERAGE_DISCLOSURE =
  'Indicative gross before fees, spread & liquidation — not a filled trade';

function compactAdversePrefix(raw) {
  const text = String(raw ?? '').trim();
  if (!text) return '';
  // Shorten verbose web labels so the 14px line stays crisp and single-line on X
  return text
    .replace(/^First 5m adverse \((Long|Short) USD\):/i, '5m $1 adverse')
    .replace(/^First 5m adverse \((Long|Short)\):/i, '5m $1 adverse')
    .replace(/\s*\([^)]*\)\s*$/, '')
    .trim();
}

function compactRecapFactLine(raw) {
  return String(raw ?? '')
    .replace(/\s*·\s*(?:Observed intraminute OHLC|Sampled minute closes|Reconstructed minute closes)\)/g, ')')
    .replace(/\s*\((?:Observed intraminute OHLC|Sampled minute closes|Reconstructed minute closes)\)/g, '')
    .trim();
}

function pillWidth(label) {
  return Math.round(Math.max(92, String(label).length * 10.6 + 32));
}

function renderPill(x, y, label, bg, border, fg) {
  const w = pillWidth(label);
  return `<g>
    <rect x="${String(x)}" y="${String(y)}" width="${String(w)}" height="34" fill="${bg}" stroke="${border}" stroke-width="1.2" />
    <text x="${String(Math.round(x + w / 2))}" y="${String(y + 22)}" text-anchor="middle" fill="${fg}" font-family="${MONO_FONT}" font-size="14" font-weight="700" letter-spacing="1.1">${escapeXml(label)}</text>
  </g>`;
}

function renderBrandLockup() {
  return `<g>
    <g transform="translate(56, 40) scale(0.19)">
      <path d="M178.41 206.91C194.343 206.91 207.26 193.993 207.26 178.06C207.26 162.127 194.343 149.21 178.41 149.21C162.477 149.21 149.56 162.127 149.56 178.06C149.56 193.993 162.477 206.91 178.41 206.91Z" fill="#FFF5F9"/>
      <path d="M65.13 72.82H0.27V137.64H65.13V72.82Z" fill="#FFF5F9"/>
      <path d="M65.4 145.64H0V210.47H65.4V145.64Z" fill="#FFF5F9"/>
      <path d="M137.99 145.64H73.13V210.47H137.99V145.64Z" fill="#FFF5F9"/>
      <path d="M137.98 0H73.13V64.82H137.98V0Z" fill="#FFF5F9"/>
      <path d="M65.13 0H0.28V64.82H65.13V0Z" fill="#FFF5F9"/>
      <path d="M210.84 0H145.98V64.82H210.84V0Z" fill="#FFF5F9"/>
      <path d="M210.84 72.82H145.98V137.64H210.84V72.82Z" fill="#FFF5F9"/>
      <path d="M73.13 72.82V137.64H137.99V72.82H73.13ZM105.56 134.08C89.63 134.08 76.71 121.17 76.71 105.23C76.71 89.29 89.63 76.39 105.56 76.39C121.49 76.39 134.41 89.3 134.41 105.23C134.41 121.16 121.49 134.08 105.56 134.08Z" fill="#FFF5F9"/>
    </g>
    <text x="110" y="68" fill="#fff5f9" font-family="${SANS_FONT}" font-size="25" font-weight="700" letter-spacing="-0.4">Plether</text>
    <line x1="208" y1="46" x2="208" y2="76" stroke="#ffab96" stroke-opacity="0.38" stroke-width="1.4" />
    <text x="224" y="68" fill="#ffb79b" font-family="${SANS_FONT}" font-size="22" font-weight="600">Macro · USD Event Lab</text>
  </g>`;
}

function renderCardShell({ accent, eyebrow, footerLeft, footerRight, body, embeddedStyle = '' }) {
  return `<svg xmlns="http://www.w3.org/2000/svg" width="${String(MACRO_CARD_WIDTH)}" height="${String(MACRO_CARD_HEIGHT)}" viewBox="0 0 ${String(MACRO_CARD_WIDTH)} ${String(MACRO_CARD_HEIGHT)}">
    <defs>
      ${embeddedStyle}
      <linearGradient id="macro-bg" x1="0" y1="0" x2="1" y2="1">
        <stop offset="0%" stop-color="#250917" />
        <stop offset="60%" stop-color="#1e0612" />
        <stop offset="100%" stop-color="#14030b" />
      </linearGradient>
      <radialGradient id="macro-glow" cx="0.86" cy="0.14" r="0.62">
        <stop offset="0%" stop-color="${accent}" stop-opacity="0.24" />
        <stop offset="100%" stop-color="${accent}" stop-opacity="0" />
      </radialGradient>
    </defs>
    <rect width="1200" height="630" fill="url(#macro-bg)" />
    <rect width="1200" height="630" fill="url(#macro-glow)" />
    <rect x="20" y="20" width="1160" height="590" fill="none" stroke="#ffab96" stroke-opacity="0.28" stroke-width="1.2" />
    <rect x="20" y="20" width="1160" height="5" fill="${accent}" />
    ${renderBrandLockup()}
    <text x="1144" y="67" text-anchor="end" fill="#ffb79b" font-family="${MONO_FONT}" font-size="15" font-weight="700" letter-spacing="1.4">${escapeXml(eyebrow.toUpperCase())}</text>
    <line x1="56" y1="92" x2="1144" y2="92" stroke="#ffab96" stroke-opacity="0.2" stroke-width="1" />
    ${body}
    <line x1="56" y1="556" x2="1144" y2="556" stroke="#ffab96" stroke-opacity="0.2" stroke-width="1" />
    <text x="56" y="588" fill="#e0cfd7" font-family="${MONO_FONT}" font-size="16" font-weight="600">${escapeXml(truncateText(footerLeft, 58))}</text>
    <text x="1144" y="588" text-anchor="end" fill="#ffb79b" font-family="${MONO_FONT}" font-size="16" font-weight="700">${escapeXml(truncateText(footerRight, 46))}</text>
  </svg>`;
}

function truncateText(value, maxChars) {
  const text = String(value ?? '');
  if (text.length <= maxChars) return text;
  return `${text.slice(0, Math.max(0, maxChars - 1)).trimEnd()}…`;
}

function renderRecapMiniChart(points, horizon, accent, markers = []) {
  const boxX = 590;
  const boxY = 108;
  const boxW = 554;
  const boxH = 278;
  const plotX = boxX + 26;
  const plotY = boxY + 48;
  const plotW = boxW - 52;
  const plotH = 180;
  const maxOffset = horizon === '15m' ? 15 : horizon === '90m' ? 90 : 60;
  const minOffset = -15;
  const spanOffset = maxOffset - minOffset;

  const valid = (Array.isArray(points) ? points : []).filter(
    (pt) => pt && typeof pt.offsetMinutes === 'number' && typeof pt.returnPct === 'number' && Number.isFinite(pt.returnPct),
  );

  if (valid.length < 2) {
    return `<g data-chart="macro-recap">
      <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.45" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
      <text x="${String(plotX)}" y="${String(boxY + 30)}" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="13.5" font-weight="700" letter-spacing="1.1">PLXY PATH (−15M → +${horizon.toUpperCase()})</text>
      <text x="${String(Math.round(boxX + boxW / 2))}" y="${String(Math.round(boxY + boxH / 2 + 8))}" text-anchor="middle" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="17">Price path pending</text>
    </g>`;
  }

  const values = valid.map((p) => p.returnPct);
  const minRaw = Math.min(0, ...values);
  const maxRaw = Math.max(0, ...values);
  const range = Math.max(maxRaw - minRaw, 0.08);
  const pad = range * 0.16;
  const yMin = minRaw - pad;
  const yMax = maxRaw + pad;
  const ySpan = yMax - yMin;

  const toX = (offset) => plotX + ((offset - minOffset) / spanOffset) * plotW;
  const toY = (val) => plotY + (1 - (val - yMin) / ySpan) * plotH;

  const zeroY = toY(0);
  const tX = toX(0);

  // Break polyline across gaps (> 1.1m jump) so missing minutes are NEVER bridged
  const pathSegments = [];
  let currentSeg = [];
  let prevOffset = null;
  for (const pt of valid) {
    const x = toX(pt.offsetMinutes);
    const y = toY(pt.returnPct);
    if (prevOffset !== null && pt.offsetMinutes - prevOffset > 1.1) {
      if (currentSeg.length > 0) pathSegments.push(currentSeg);
      currentSeg = [{ x, y }];
    } else {
      currentSeg.push({ x, y });
    }
    prevOffset = pt.offsetMinutes;
  }
  if (currentSeg.length > 0) pathSegments.push(currentSeg);

  const pathD = pathSegments
    .map((seg) =>
      seg
        .map((c, idx) => `${idx === 0 ? 'M' : 'L'}${c.x.toFixed(1)},${c.y.toFixed(1)}`)
        .join(' '),
    )
    .join(' ');

  const endPt = valid[valid.length - 1];
  const endX = toX(endPt.offsetMinutes);
  const endY = toY(endPt.returnPct);
  const highLabel = `+${maxRaw.toFixed(2)}%`;
  const lowLabel = `${minRaw < 0 ? '−' : '+'}${Math.abs(minRaw).toFixed(2)}%`;

  const markerSvg = (Array.isArray(markers) ? markers : [])
    .filter(
      (m) =>
        m &&
        typeof m.offsetMinutes === 'number' &&
        m.offsetMinutes > minOffset &&
        m.offsetMinutes <= maxOffset &&
        m.offsetMinutes !== 0,
    )
    .map((m) => {
      const mx = toX(m.offsetMinutes);
      const alignRight = mx > plotX + plotW - 125;
      return `<g data-marker-offset="${String(m.offsetMinutes)}">
        <line x1="${mx.toFixed(1)}" y1="${String(plotY)}" x2="${mx.toFixed(1)}" y2="${String(plotY + plotH)}" stroke="#6ee7ff" stroke-opacity="0.7" stroke-width="1.5" stroke-dasharray="4 3" />
        <text x="${(alignRight ? mx - 6 : mx + 6).toFixed(1)}" y="${String(plotY + 15)}" text-anchor="${alignRight ? 'end' : 'start'}" fill="#6ee7ff" font-family="${MONO_FONT}" font-size="12.5" font-weight="700">${escapeXml(m.label)}</text>
      </g>`;
    })
    .join('');

  const presserTickSvg =
    horizon === '90m'
      ? `<text x="${toX(30).toFixed(1)}" y="${String(boxY + boxH - 15)}" text-anchor="middle" fill="#6ee7ff" font-family="${MONO_FONT}" font-size="13" font-weight="600">+30m</text>`
      : '';

  return `<g data-chart="macro-recap">
    <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.45" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
    <text x="${String(plotX)}" y="${String(boxY + 30)}" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="13.5" font-weight="700" letter-spacing="1.0">PLXY MOVE (−15M → +${horizon.toUpperCase()})</text>
    <text x="${String(plotX + plotW)}" y="${String(boxY + 30)}" text-anchor="end" fill="#fff5f9" font-family="${MONO_FONT}" font-size="13.5" font-weight="600">High ${escapeXml(highLabel)} · Low ${escapeXml(lowLabel)}</text>
    <line x1="${String(plotX)}" y1="${zeroY.toFixed(1)}" x2="${String(plotX + plotW)}" y2="${zeroY.toFixed(1)}" stroke="#ffab96" stroke-opacity="0.34" stroke-width="1.2" stroke-dasharray="4 4" />
    <line x1="${tX.toFixed(1)}" y1="${String(plotY)}" x2="${tX.toFixed(1)}" y2="${String(plotY + plotH)}" stroke="#f7d977" stroke-opacity="0.7" stroke-width="1.5" stroke-dasharray="3 3" />
    <text x="${(tX + 6).toFixed(1)}" y="${String(plotY + 15)}" fill="#f7d977" font-family="${MONO_FONT}" font-size="13" font-weight="700">T</text>
    ${markerSvg}
    <path d="${pathD}" fill="none" stroke="${accent}" stroke-width="3.6" stroke-linejoin="round" stroke-linecap="round" />
    <circle cx="${endX.toFixed(1)}" cy="${endY.toFixed(1)}" r="10.5" fill="${accent}" fill-opacity="0.22" />
    <circle cx="${endX.toFixed(1)}" cy="${endY.toFixed(1)}" r="5.2" fill="${accent}" />
    <text x="${String(plotX)}" y="${String(boxY + boxH - 15)}" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="13" font-weight="600">−15m</text>
    <text x="${tX.toFixed(1)}" y="${String(boxY + boxH - 15)}" text-anchor="middle" fill="#f7d977" font-family="${MONO_FONT}" font-size="13" font-weight="700">0m (T)</text>
    ${presserTickSvg}
    <text x="${String(plotX + plotW)}" y="${String(boxY + boxH - 15)}" text-anchor="end" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="13" font-weight="600">+${horizon}</text>
  </g>`;
}

function renderLeverageStrip(x, y, w, tiers, adverseLabel) {
  const height = 100;
  const tierCount = tiers.length || 3;
  const colW = w / tierCount;
  const cols = tiers
    .map((t, idx) => {
      const cx = Math.round(x + idx * colW);
      const divider =
        idx > 0
          ? `<line x1="${String(cx)}" y1="${String(y + 12)}" x2="${String(cx)}" y2="${String(y + 66)}" stroke="#ffab96" stroke-opacity="0.22" stroke-width="1" />`
          : '';
      return `<g>
        ${divider}
        <text x="${String(cx + 20)}" y="${String(y + 24)}" fill="#ffb79b" font-family="${MONO_FONT}" font-size="13.5" font-weight="700" letter-spacing="0.6">${String(t.leverage)}× INDICATIVE GROSS</text>
        <text x="${String(cx + 20)}" y="${String(y + 58)}" fill="#fff5f9" font-family="${MONO_FONT}" font-size="30" font-weight="800">${escapeXml(t.grossText)} <tspan fill="#c4a9b5" font-size="14" font-weight="600">on margin</tspan></text>
      </g>`;
    })
    .join('');

  const shortAdverse = compactAdversePrefix(adverseLabel);
  const bottomNote = shortAdverse
    ? `${shortAdverse} · ${COMPACT_CARD_LEVERAGE_DISCLOSURE}`
    : COMPACT_CARD_LEVERAGE_DISCLOSURE;

  return `<g data-section="indicative-leverage">
    <rect x="${String(x)}" y="${String(y)}" width="${String(w)}" height="${String(height)}" fill="#3b212d" fill-opacity="0.44" stroke="#ffab96" stroke-opacity="0.28" stroke-width="1" />
    ${cols}
    <line x1="${String(x + 16)}" y1="${String(y + 72)}" x2="${String(x + w - 16)}" y2="${String(y + 72)}" stroke="#ffab96" stroke-opacity="0.16" stroke-width="1" />
    <text x="${String(x + 20)}" y="${String(y + 91)}" fill="#e0cfd7" font-family="${SANS_FONT}" font-size="14" font-weight="500">${escapeXml(truncateText(bottomNote, 114))}</text>
  </g>`;
}

export function buildMacroMatrixCardSvg(data, embeddedStyle = '') {
  const accent = '#ffb79b';
  const utcLabel = formatUtcCardStamp(data.effectiveAt);
  const consensusLine = data.consensusText
    ? `Consensus ${data.consensusText}${data.previousText ? ` · Prev ${data.previousText}` : ''}`
    : data.previousText
      ? `Prev ${data.previousText} · Awaiting consensus`
      : 'Scheduled release · Awaiting consensus';

  let middleSvg = '';
  if (data.scheduleOnly) {
    middleSvg = `
      <rect x="56" y="236" width="1088" height="184" fill="#3b212d" fill-opacity="0.42" stroke="#ffab96" stroke-opacity="0.24" stroke-width="1" />
      <text x="84" y="286" fill="#ffb79b" font-family="${MONO_FONT}" font-size="15" font-weight="700" letter-spacing="1.2">HISTORICAL SCENARIO MATRIX</text>
      <text x="84" y="334" fill="#fff5f9" font-family="${SANS_FONT}" font-size="28" font-weight="700">No matching surprise history yet</text>
      <text x="84" y="378" fill="#e0cfd7" font-family="${SANS_FONT}" font-size="18">Surprise history populates with dated pre-release estimates and verified PLXY windows.</text>
    `;
  } else {
    const rowYStart = 236;
    const rowH = 58;
    const rows = (data.scenarios || []).slice(0, 3).map((row, idx) => {
      const ry = rowYStart + idx * (rowH + 7);
      const badgeColor =
        row.direction === 'positive' ? '#00ff99' : row.direction === 'negative' ? '#ff572d' : '#f7d977';
      const sampleTag = row.smallSample ? ' · Small sample' : '';
      const isEmpty = row.matchingCount === 0;
      const rightText = isEmpty ? '—' : row.moveText;
      const rightColor = isEmpty ? '#aa98a0' : badgeColor;
      return `<g>
        <rect x="56" y="${String(ry)}" width="1088" height="${String(rowH)}" fill="#3b212d" fill-opacity="0.48" stroke="#ffab96" stroke-opacity="0.24" stroke-width="1" />
        <rect x="56" y="${String(ry)}" width="6" height="${String(rowH)}" fill="${badgeColor}" />
        <text x="80" y="${String(ry + 37)}" fill="#fff5f9" font-family="${SANS_FONT}" font-size="21" font-weight="700">${escapeXml(row.label)}</text>
        <text x="320" y="${String(ry + 37)}" fill="${isEmpty ? '#aa98a0' : '#e0cfd7'}" font-family="${SANS_FONT}" font-size="18" font-weight="500">${escapeXml(`${row.summaryText}${sampleTag}`)}</text>
        <text x="1120" y="${String(ry + 38)}" text-anchor="end" fill="${rightColor}" font-family="${MONO_FONT}" font-size="24" font-weight="800">${escapeXml(rightText)}</text>
      </g>`;
    }).join('');
    middleSvg = rows;
  }

  const tiers = (data.leverageStrip || []).map((t) => ({
    leverage: t.leverage,
    grossText: t.grossMoveText,
  }));

  const body = `
    ${renderPill(56, 108, data.catalystKey.toUpperCase(), '#3b212d', '#ffab9677', '#fff5f9')}
    ${renderPill(56 + pillWidth(data.catalystKey.toUpperCase()) + 12, 108, data.referencePeriodLabel.toUpperCase(), '#3b212d', '#ffab9644', '#e0cfd7')}
    <text x="1144" y="132" text-anchor="end" fill="#f7d977" font-family="${MONO_FONT}" font-size="17" font-weight="700">${escapeXml(utcLabel)}</text>
    <text x="56" y="184" fill="#fff5f9" font-family="${SANS_FONT}" font-size="36" font-weight="700">${escapeXml(truncateText(data.catalystTitle, 44))}</text>
    <text x="56" y="218" fill="#e0cfd7" font-family="${MONO_FONT}" font-size="19" font-weight="600">${escapeXml(consensusLine)}</text>
    ${middleSvg}
    ${renderLeverageStrip(56, 442, 1088, tiers, data.adverseExcursionText || '')}
  `;

  const shortDate = formatUtcShortDate(data.asOfIso);
  return renderCardShell({
    accent,
    eyebrow: data.scheduleOnly ? 'Macro Schedule Preview' : 'Macro Scenario Matrix',
    footerLeft: shortDate ? `${data.evidenceLabel} · ${shortDate}` : data.evidenceLabel,
    footerRight: formatCardFooterRight(data.canonicalUrl, data.networkName),
    body,
    embeddedStyle,
  });
}

export function buildMacroRecapCardSvg(data, embeddedStyle = '') {
  const accent =
    data.returnPct > 0 ? '#00ff99' : data.returnPct < 0 ? '#ff572d' : '#f7d977';
  const horizonTag = `+${String(data.horizon).toUpperCase()} ${data.priceOnly ? 'PRICE-ONLY SNAPSHOT' : 'RECAP'}`;
  const pill1W = pillWidth(data.catalystKey.toUpperCase());
  const pill2X = 56 + pill1W + 10;
  const pill2W = pillWidth(horizonTag);

  let headlinePrint;
  if (data.priceOnly) {
    headlinePrint = 'Official result pending · Price-only';
  } else if (data.firstActualText && data.consensusText) {
    headlinePrint = `Actual ${data.firstActualText} vs ${data.consensusText} est`;
  } else if (data.firstActualText) {
    headlinePrint = `Actual ${data.firstActualText}`;
  } else {
    headlinePrint = 'Official result pending';
  }

  const tiers = (data.leverageScale?.tiers || []).map((t) => ({
    leverage: t.leverage,
    grossText:
      t.indicativeGrossMovePct != null && Number.isFinite(t.indicativeGrossMovePct)
        ? `${t.indicativeGrossMovePct.toFixed(1)}%`
        : '—',
  }));

  const adverseText =
    data.leverageScale?.adverseExcursionPct != null &&
    Number.isFinite(data.leverageScale.adverseExcursionPct)
      ? `${data.leverageScale.adverseExcursionLabel}: ${data.leverageScale.adverseExcursionPct.toFixed(2)}%`
      : data.earlyMovementFact || 'First 5m excursion unavailable';

  const thirdPillText = data.surpriseLabel
    ? data.surpriseLabel.toUpperCase()
    : data.reversalOutcomeLabel
      ? data.reversalOutcomeLabel.toUpperCase()
      : null;
  const thirdPillColor = data.surpriseLabel ? '#f7d977' : '#6ee7ff';
  const factLineText = compactRecapFactLine(data.reversalFact || data.earlyMovementFact);

  const body = `
    ${renderPill(56, 108, data.catalystKey.toUpperCase(), '#3b212d', '#ffab9677', '#fff5f9')}
    ${renderPill(pill2X, 108, horizonTag, `${accent}22`, `${accent}88`, accent)}
    ${thirdPillText ? renderPill(pill2X + pill2W + 10, 108, thirdPillText, '#3b212d', `${thirdPillColor}88`, thirdPillColor) : ''}
    <text x="56" y="178" fill="#fff5f9" font-family="${SANS_FONT}" font-size="25" font-weight="700">${escapeXml(truncateText(data.catalystTitle, 38))}</text>
    <text x="56" y="208" fill="#e0cfd7" font-family="${MONO_FONT}" font-size="16.5" font-weight="600">${escapeXml(truncateText(`${data.referencePeriodLabel} · ${headlinePrint}`, 46))}</text>
    <text x="56" y="246" fill="#c4a9b5" font-family="${MONO_FONT}" font-size="14" font-weight="700" letter-spacing="1.2">PLXY +${escapeXml(String(data.horizon).toUpperCase())} RETURN</text>
    <text x="56" y="334" fill="${accent}" font-family="${MONO_FONT}" font-size="90" font-weight="800">${escapeXml(data.returnText)}</text>
    <text x="56" y="376" fill="#fff5f9" font-family="${SANS_FONT}" font-size="18" font-weight="600">${escapeXml(truncateText(data.rankLabel ?? data.secondaryHorizonLabel ?? formatUtcCardStamp(data.effectiveAt), 46))}</text>
    ${renderRecapMiniChart(data.chartPoints, data.horizon, accent, data.markers)}
    <text x="56" y="422" fill="#e0cfd7" font-family="${SANS_FONT}" font-size="16" font-weight="600">${escapeXml(truncateText(factLineText, 96))}</text>
    ${renderLeverageStrip(56, 442, 1088, tiers, adverseText)}
  `;

  const shortDate = formatUtcShortDate(data.asOfIso);
  return renderCardShell({
    accent,
    eyebrow: data.priceOnly ? `Price-Only +${String(data.horizon)} Snapshot` : `Macro +${String(data.horizon)} Recap`,
    footerLeft: shortDate ? `${data.evidenceLabel} · ${shortDate}` : data.evidenceLabel,
    footerRight: formatCardFooterRight(data.canonicalUrl, data.networkName),
    body,
    embeddedStyle,
  });
}

export function buildMacroOgScheduleSvg({ title, subtitle, effectiveAt, evidenceLabel, canonicalUrl, networkName }) {
  const accent = '#ffb79b';
  const body = `
    ${renderPill(56, 124, 'USD EVENT LAB', '#3b212d', '#ffab9677', '#fff5f9')}
    <text x="56" y="228" fill="#fff5f9" font-family="${SANS_FONT}" font-size="44" font-weight="700">${escapeXml(truncateText(title, 46))}</text>
    <text x="56" y="280" fill="#e0cfd7" font-family="${SANS_FONT}" font-size="22">${escapeXml(truncateText(subtitle, 84))}</text>
    <rect x="56" y="346" width="1088" height="122" fill="#3b212d" fill-opacity="0.42" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
    <text x="84" y="388" fill="#c4a9b5" font-family="${MONO_FONT}" font-size="14" font-weight="700" letter-spacing="1.2">SCHEDULED RELEASE (UTC)</text>
    <text x="84" y="436" fill="#f7d977" font-family="${MONO_FONT}" font-size="30" font-weight="700">${escapeXml(effectiveAt ? formatUtcCardStamp(effectiveAt) : 'US Nonfarm Payrolls & US CPI')}</text>
  `;
  return renderCardShell({
    accent,
    eyebrow: 'Plether Macro · USD Event Lab',
    footerLeft: evidenceLabel || 'Measured PLXY price paths · Public read-only telemetry',
    footerRight: formatCardFooterRight(canonicalUrl, networkName),
    body,
  });
}
