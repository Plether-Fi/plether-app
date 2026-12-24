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

function pillWidth(label) {
  return Math.round(Math.max(96, String(label).length * 9.8 + 30));
}

function renderPill(x, y, label, bg, border, fg) {
  const w = pillWidth(label);
  return `<g>
    <rect x="${String(x)}" y="${String(y)}" width="${String(w)}" height="32" fill="${bg}" stroke="${border}" stroke-width="1.2" />
    <text x="${String(Math.round(x + w / 2))}" y="${String(y + 21)}" text-anchor="middle" fill="${fg}" font-family="${MONO_FONT}" font-size="13" font-weight="700" letter-spacing="1.1">${escapeXml(label)}</text>
  </g>`;
}

function renderBrandLockup() {
  return `<g>
    <g transform="translate(56, 44) scale(0.19)">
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
    <text x="110" y="72" fill="#fff5f9" font-family="${SANS_FONT}" font-size="24" font-weight="700" letter-spacing="-0.4">Plether</text>
    <line x1="205" y1="50" x2="205" y2="80" stroke="#ffab96" stroke-opacity="0.38" stroke-width="1.4" />
    <text x="220" y="72" fill="#ffab96" font-family="${SANS_FONT}" font-size="22" font-weight="600">Macro · USD Event Lab</text>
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
    <rect x="20" y="20" width="1160" height="4" fill="${accent}" />
    ${renderBrandLockup()}
    <text x="1144" y="70" text-anchor="end" fill="#ffab96" font-family="${MONO_FONT}" font-size="13" font-weight="700" letter-spacing="1.4">${escapeXml(eyebrow.toUpperCase())}</text>
    <line x1="56" y1="98" x2="1144" y2="98" stroke="#ffab96" stroke-opacity="0.2" stroke-width="1" />
    ${body}
    <line x1="56" y1="556" x2="1144" y2="556" stroke="#ffab96" stroke-opacity="0.2" stroke-width="1" />
    <text x="56" y="586" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="13" font-weight="600">${escapeXml(footerLeft)}</text>
    <text x="1144" y="586" text-anchor="end" fill="#ffab96" font-family="${MONO_FONT}" font-size="13" font-weight="600">${escapeXml(footerRight)}</text>
  </svg>`;
}

function truncateText(value, maxChars) {
  const text = String(value ?? '');
  if (text.length <= maxChars) return text;
  return `${text.slice(0, Math.max(0, maxChars - 1)).trimEnd()}…`;
}

function renderRecapMiniChart(points, horizon, accent, markers = []) {
  const boxX = 596;
  const boxY = 118;
  const boxW = 548;
  const boxH = 268;
  const plotX = boxX + 26;
  const plotY = boxY + 46;
  const plotW = boxW - 52;
  const plotH = 174;
  const maxOffset = horizon === '15m' ? 15 : horizon === '90m' ? 90 : 60;
  const minOffset = -15;
  const spanOffset = maxOffset - minOffset;

  const valid = (Array.isArray(points) ? points : []).filter(
    (pt) => pt && typeof pt.offsetMinutes === 'number' && typeof pt.returnPct === 'number' && Number.isFinite(pt.returnPct),
  );

  if (valid.length < 2) {
    return `<g data-chart="macro-recap">
      <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.45" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
      <text x="${String(plotX)}" y="${String(boxY + 28)}" fill="#aa98a0" font-family="${MONO_FONT}" font-size="12" font-weight="700" letter-spacing="1.2">PLXY PATH (−15M → +${horizon.toUpperCase()})</text>
      <text x="${String(Math.round(boxX + boxW / 2))}" y="${String(Math.round(boxY + boxH / 2 + 8))}" text-anchor="middle" fill="#aa98a0" font-family="${SANS_FONT}" font-size="15">Price path pending</text>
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
      const alignRight = mx > plotX + plotW - 110;
      return `<g data-marker-offset="${String(m.offsetMinutes)}">
        <line x1="${mx.toFixed(1)}" y1="${String(plotY)}" x2="${mx.toFixed(1)}" y2="${String(plotY + plotH)}" stroke="#6ee7ff" stroke-opacity="0.7" stroke-width="1.4" stroke-dasharray="4 3" />
        <text x="${(alignRight ? mx - 5 : mx + 5).toFixed(1)}" y="${String(plotY + 13)}" text-anchor="${alignRight ? 'end' : 'start'}" fill="#6ee7ff" font-family="${MONO_FONT}" font-size="11" font-weight="700">${escapeXml(m.label)}</text>
      </g>`;
    })
    .join('');

  const presserTickSvg =
    horizon === '90m'
      ? `<text x="${toX(30).toFixed(1)}" y="${String(boxY + boxH - 16)}" text-anchor="middle" fill="#6ee7ff" font-family="${MONO_FONT}" font-size="11">+30m</text>`
      : '';

  return `<g data-chart="macro-recap">
    <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.45" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
    <text x="${String(plotX)}" y="${String(boxY + 28)}" fill="#aa98a0" font-family="${MONO_FONT}" font-size="12" font-weight="700" letter-spacing="1.2">PLXY RELATIVE MOVE (−15M → +${horizon.toUpperCase()})</text>
    <text x="${String(plotX + plotW)}" y="${String(boxY + 28)}" text-anchor="end" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="12">High ${escapeXml(highLabel)} · Low ${escapeXml(lowLabel)}</text>
    <line x1="${String(plotX)}" y1="${zeroY.toFixed(1)}" x2="${String(plotX + plotW)}" y2="${zeroY.toFixed(1)}" stroke="#ffab96" stroke-opacity="0.34" stroke-width="1" stroke-dasharray="4 4" />
    <line x1="${tX.toFixed(1)}" y1="${String(plotY)}" x2="${tX.toFixed(1)}" y2="${String(plotY + plotH)}" stroke="#f7d977" stroke-opacity="0.65" stroke-width="1.4" stroke-dasharray="3 3" />
    <text x="${(tX + 5).toFixed(1)}" y="${String(plotY + 13)}" fill="#f7d977" font-family="${MONO_FONT}" font-size="11" font-weight="700">T</text>
    ${markerSvg}
    <path d="${pathD}" fill="none" stroke="${accent}" stroke-width="3" stroke-linejoin="round" stroke-linecap="round" />
    <circle cx="${endX.toFixed(1)}" cy="${endY.toFixed(1)}" r="9" fill="${accent}" fill-opacity="0.2" />
    <circle cx="${endX.toFixed(1)}" cy="${endY.toFixed(1)}" r="4.5" fill="${accent}" />
    <text x="${String(plotX)}" y="${String(boxY + boxH - 16)}" fill="#aa98a0" font-family="${MONO_FONT}" font-size="11">−15m</text>
    <text x="${tX.toFixed(1)}" y="${String(boxY + boxH - 16)}" text-anchor="middle" fill="#f7d977" font-family="${MONO_FONT}" font-size="11">0m (T)</text>
    ${presserTickSvg}
    <text x="${String(plotX + plotW)}" y="${String(boxY + boxH - 16)}" text-anchor="end" fill="#aa98a0" font-family="${MONO_FONT}" font-size="11">+${horizon}</text>
  </g>`;
}

function renderLeverageStrip(x, y, w, tiers, adverseLabel, disclosure) {
  const height = 84;
  const tierCount = tiers.length || 3;
  const colW = w / tierCount;
  const cols = tiers
    .map((t, idx) => {
      const cx = Math.round(x + idx * colW);
      const divider =
        idx > 0
          ? `<line x1="${String(cx)}" y1="${String(y + 12)}" x2="${String(cx)}" y2="${String(y + height - 24)}" stroke="#ffab96" stroke-opacity="0.22" stroke-width="1" />`
          : '';
      return `<g>
        ${divider}
        <text x="${String(cx + 18)}" y="${String(y + 24)}" fill="#ffab96" font-family="${MONO_FONT}" font-size="12" font-weight="700">${String(t.leverage)}× INDICATIVE GROSS</text>
        <text x="${String(cx + 18)}" y="${String(y + 49)}" fill="#fff5f9" font-family="${MONO_FONT}" font-size="20" font-weight="700">${escapeXml(t.grossText)} <tspan fill="#aa98a0" font-size="12" font-weight="600">gross on margin</tspan></text>
      </g>`;
    })
    .join('');

  return `<g data-section="indicative-leverage">
    <rect x="${String(x)}" y="${String(y)}" width="${String(w)}" height="${String(height)}" fill="#3b212d" fill-opacity="0.4" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
    ${cols}
    <text x="${String(x + 18)}" y="${String(y + height - 9)}" fill="#aa98a0" font-family="${SANS_FONT}" font-size="11">${escapeXml(adverseLabel)} · ${escapeXml(disclosure)}</text>
  </g>`;
}

export function buildMacroMatrixCardSvg(data, embeddedStyle = '') {
  const accent = '#ffab96';
  const utcLabel = formatUtcCardStamp(data.effectiveAt);
  const consensusLine = data.consensusText
    ? `Consensus ${data.consensusText}${data.previousText ? ` · Prev ${data.previousText}` : ''}`
    : data.previousText
      ? `Prev ${data.previousText} · Consensus pending`
      : 'Scheduled release · Consensus pending';

  let middleSvg = '';
  if (data.scheduleOnly) {
    middleSvg = `
      <rect x="56" y="238" width="1088" height="172" fill="#3b212d" fill-opacity="0.42" stroke="#ffab96" stroke-opacity="0.24" stroke-width="1" />
      <text x="84" y="286" fill="#ffab96" font-family="${MONO_FONT}" font-size="13" font-weight="700" letter-spacing="1.2">HISTORICAL SCENARIO MATRIX</text>
      <text x="84" y="328" fill="#fff5f9" font-family="${SANS_FONT}" font-size="24" font-weight="700">No matching surprise history yet</text>
      <text x="84" y="366" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="16">Historical surprise comparisons populate only with dated pre-release survey estimates and verified PLXY price windows.</text>
    `;
  } else {
    const rowYStart = 238;
    const rowH = 56;
    const rows = (data.scenarios || []).slice(0, 3).map((row, idx) => {
      const ry = rowYStart + idx * (rowH + 6);
      const badgeColor =
        row.direction === 'positive' ? '#00ff99' : row.direction === 'negative' ? '#ff572d' : '#f7d977';
      const sampleTag = row.smallSample ? ' · Small sample' : '';
      return `<g>
        <rect x="56" y="${String(ry)}" width="1088" height="${String(rowH)}" fill="#3b212d" fill-opacity="0.45" stroke="#ffab96" stroke-opacity="0.22" stroke-width="1" />
        <rect x="56" y="${String(ry)}" width="5" height="${String(rowH)}" fill="${badgeColor}" />
        <text x="80" y="${String(ry + 35)}" fill="#fff5f9" font-family="${SANS_FONT}" font-size="18" font-weight="700">${escapeXml(row.label)}</text>
        <text x="310" y="${String(ry + 35)}" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="16">${escapeXml(`${row.summaryText}${sampleTag}`)}</text>
        <text x="1120" y="${String(ry + 35)}" text-anchor="end" fill="${badgeColor}" font-family="${MONO_FONT}" font-size="17" font-weight="700">${escapeXml(row.moveText)}</text>
      </g>`;
    }).join('');
    middleSvg = rows;
  }

  const tiers = (data.leverageStrip || []).map((t) => ({
    leverage: t.leverage,
    grossText: t.grossMoveText,
  }));

  const body = `
    ${renderPill(56, 118, data.catalystKey.toUpperCase(), '#3b212d', '#ffab9677', '#fff5f9')}
    ${renderPill(56 + pillWidth(data.catalystKey.toUpperCase()) + 12, 118, data.referencePeriodLabel.toUpperCase(), '#3b212d', '#ffab9644', '#d8cbd0')}
    <text x="1144" y="140" text-anchor="end" fill="#f7d977" font-family="${MONO_FONT}" font-size="15" font-weight="700">${escapeXml(utcLabel)}</text>
    <text x="56" y="192" fill="#fff5f9" font-family="${SANS_FONT}" font-size="34" font-weight="700">${escapeXml(data.catalystTitle)}</text>
    <text x="56" y="222" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="16" font-weight="600">${escapeXml(consensusLine)}</text>
    ${middleSvg}
    ${renderLeverageStrip(56, 444, 1088, tiers, data.adverseExcursionText || '', data.leverageDisclosure || '')}
  `;

  return renderCardShell({
    accent,
    eyebrow: data.scheduleOnly ? 'Macro Schedule Preview' : 'Macro Scenario Matrix',
    footerLeft: `${data.evidenceLabel} · As of ${formatUtcCardStamp(data.asOfIso)}`,
    footerRight: `${data.canonicalUrl.replace(/^https?:\/\//, '')} · ${data.networkName}`,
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
    headlinePrint = `Actual ${data.firstActualText} vs ${data.consensusText} est${data.surpriseLabel ? ` · ${data.surpriseLabel}` : ''}`;
  } else if (data.firstActualText) {
    headlinePrint = `Actual ${data.firstActualText} · Unclassified`;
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
  const factLineText = data.reversalFact || data.earlyMovementFact;

  const body = `
    ${renderPill(56, 118, data.catalystKey.toUpperCase(), '#3b212d', '#ffab9677', '#fff5f9')}
    ${renderPill(pill2X, 118, horizonTag, `${accent}22`, `${accent}88`, accent)}
    ${thirdPillText ? renderPill(pill2X + pill2W + 10, 118, thirdPillText, '#3b212d', `${thirdPillColor}88`, thirdPillColor) : ''}
    <text x="56" y="184" fill="#fff5f9" font-family="${SANS_FONT}" font-size="24" font-weight="700">${escapeXml(truncateText(data.catalystTitle, 34))}</text>
    <text x="56" y="210" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="13.5" font-weight="600">${escapeXml(truncateText(`${data.referencePeriodLabel} · ${headlinePrint}`, 56))}</text>
    <text x="56" y="248" fill="#aa98a0" font-family="${MONO_FONT}" font-size="13" font-weight="700" letter-spacing="1.2">PLXY +${escapeXml(String(data.horizon).toUpperCase())} RETURN</text>
    <text x="56" y="324" fill="${accent}" font-family="${MONO_FONT}" font-size="74" font-weight="800">${escapeXml(data.returnText)}</text>
    <text x="56" y="362" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="15" font-weight="600">${escapeXml(truncateText(data.rankLabel ?? data.secondaryHorizonLabel ?? formatUtcCardStamp(data.effectiveAt), 56))}</text>
    ${renderRecapMiniChart(data.chartPoints, data.horizon, accent, data.markers)}
    <text x="56" y="414" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="14" font-weight="500">${escapeXml(truncateText(factLineText, 116))}</text>
    ${renderLeverageStrip(56, 434, 1088, tiers, adverseText, data.leverageScale?.disclosure || '')}
  `;

  return renderCardShell({
    accent,
    eyebrow: data.priceOnly ? `Price-Only ${String(data.horizon)} Snapshot` : `Macro +${String(data.horizon)} Recap`,
    footerLeft: `${data.evidenceLabel} · As of ${formatUtcCardStamp(data.asOfIso)}`,
    footerRight: `${data.canonicalUrl.replace(/^https?:\/\//, '')} · ${data.networkName}`,
    body,
    embeddedStyle,
  });
}

export function buildMacroOgScheduleSvg({ title, subtitle, effectiveAt, evidenceLabel, canonicalUrl, networkName }) {
  const accent = '#ffab96';
  const body = `
    ${renderPill(56, 128, 'USD EVENT LAB', '#3b212d', '#ffab9677', '#fff5f9')}
    <text x="56" y="232" fill="#fff5f9" font-family="${SANS_FONT}" font-size="42" font-weight="700">${escapeXml(truncateText(title, 48))}</text>
    <text x="56" y="284" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="21">${escapeXml(truncateText(subtitle, 88))}</text>
    <rect x="56" y="346" width="1088" height="118" fill="#3b212d" fill-opacity="0.42" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
    <text x="84" y="388" fill="#aa98a0" font-family="${MONO_FONT}" font-size="13" font-weight="700" letter-spacing="1.2">SCHEDULED RELEASE (UTC)</text>
    <text x="84" y="432" fill="#f7d977" font-family="${MONO_FONT}" font-size="28" font-weight="700">${escapeXml(effectiveAt ? formatUtcCardStamp(effectiveAt) : 'US Nonfarm Payrolls & US CPI')}</text>
  `;
  return renderCardShell({
    accent,
    eyebrow: 'Plether Macro · USD Event Lab',
    footerLeft: evidenceLabel || 'Measured PLXY price paths · Public read-only telemetry',
    footerRight: `${String(canonicalUrl || 'insights.plether.com/macro').replace(/^https?:\/\//, '')}${networkName ? ` · ${networkName}` : ''}`,
    body,
  });
}
