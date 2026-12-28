import { indexCurrencies } from '../hedge/reference.ts';

/**
 * Pure SVG renderer for Plether Macro social cards (macro_matrix & macro_recap)
 * and static/dynamic Open Graph cards.
 *
 * Shared across:
 *  - src/utils/shareCard.ts (browser 2400x1260 export via canvas 2x)
 *  - scripts/render-macro-card.mjs (`npm run macro:card` 2400x1260 PNG via resvg)
 *  - src/og/ogCardSvg.js (Worker 1200x630 OG PNG via resvg)
 *
 * Keep the same headline and layout across all three renderers.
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

function renderBrandLockup() {
  return `<g>
    <g transform="translate(56, 45) scale(0.19)">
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
    <text x="110" y="73" fill="#fff5f9" font-family="${SANS_FONT}" font-size="25" font-weight="700" letter-spacing="-0.4">Plether</text>
    <line x1="208" y1="50" x2="208" y2="80" stroke="#ffab96" stroke-opacity="0.38" stroke-width="1.4" />
    <text x="224" y="73" fill="#ffb79b" font-family="${SANS_FONT}" font-size="22" font-weight="600">Macro</text>
  </g>`;
}

const PEACH = '#ffb79b';
// Self-contained PNGs use the Plum palette, including in the OG worker.
const GREEN = '#77e7b5';
const RED = '#ff97ad';
const INK = '#fff5f9';
const SUBTLE = '#c9b5c8';

export function macroCardReturnText(value) {
  if (!Number.isFinite(value)) return '—';
  const magnitude = Math.abs(value);
  if (magnitude === 0) return '0.00%';
  const sign = value > 0 ? '+' : '−';
  if (magnitude < 0.0005) return sign + '<0.001%';
  return sign + magnitude.toFixed(magnitude < 0.005 ? 3 : 2) + '%';
}

function utc(iso) {
  if (!iso) return null;
  const d = new Date(iso);
  if (!Number.isFinite(d.getTime())) return null;
  const month = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sept', 'Oct', 'Nov', 'Dec'][d.getUTCMonth()];
  return { date: `${d.getUTCDate()} ${month} ${d.getUTCFullYear()}`, time: d.toISOString().slice(11, 16) };
}

// Each card has one takeaway. A magnitude has no direction, so reserve the
// green and red palette for the signed change on a completed checkpoint.
function cardFact(data) {
  const title = (data.catalystTitle || data.title || 'Macro events').replace(' & Press Conference', '');
  const release = utc(data.effectiveAt);
  const stamp = release ? `${release.date} · ${release.time} UTC` : '';
  if (data.schedulingStatus === 'delayed' || data.schedulingStatus === 'cancelled') {
    return { title, value: data.schedulingStatus === 'delayed' ? 'Delayed' : 'Cancelled',
      caption: data.referencePeriodLabel || '', stamp: '', accent: PEACH };
  }
  if (data.kind === 'macro_recap') {
    const value = macroCardReturnText(data.returnPct);
    const accent = data.returnPct > 0 ? GREEN : data.returnPct < 0 ? RED : PEACH;
    const minutes = Number.parseInt(data.horizon, 10);
    const caption = `PLXY return after ${minutes} minutes${data.priceOnly ? ' · Price only' : ''}`;
    const summary = `PLXY ${value} after ${minutes} minutes${data.priceOnly ? ' (price only)' : ''}.`;
    return { title, value, caption, stamp, accent, summary };
  }
  if (!data.scheduleOnly && Number.isFinite(data.medianAbs15mPct) && data.eligiblePriceCount > 0) {
    const magnitude = Math.abs(data.medianAbs15mPct);
    const value = magnitude > 0 && magnitude < 0.005 ? '<0.01%' : `${magnitude.toFixed(2)}%`;
    const caption = `Median absolute 15-minute PLXY move · ${data.eligiblePriceCount} prior releases`;
    const summary = `The median absolute PLXY move after 15 minutes was ${value} across ${data.eligiblePriceCount} prior releases.`;
    return { title, value, caption, stamp, accent: PEACH, summary };
  }
  const start = utc(data.sessionWindow?.startAt);
  const end = utc(data.sessionWindow?.endAt);
  if (start && end) {
    const value = `${start.time}–${end.time}`;
    return { title, value, caption: 'Decision window in UTC', stamp: start.date, accent: PEACH,
      summary: `Decision window ${value} UTC.` };
  }
  if (release) {
    const value = `${release.time} UTC`;
    const date = release.date.replace(/^(\d) /, '0$1 ');
    return { title, value, caption: release.date, stamp: '', accent: PEACH, summary: `${date}, ${value}` };
  }
  return { title: '', value: title, caption: data.subtitle || 'Release time to be confirmed', stamp: '', accent: PEACH };
}

export function macroCardText(data) {
  if (data.story) return data.story.text;
  const { title, value, caption, stamp, summary } = cardFact(data);
  return [title, stamp, summary || [value, caption].filter(Boolean).join(' · ')].filter(Boolean).join(' · ');
}

// Estimate text width in ems for the worker and CLI, which have no browser
// text metrics. Keep equal-sized figures on both sides of each comparison.
function textWidth(value) {
  let ems = 0;
  for (const c of value) {
    ems += /[iljI .,:·]/.test(c) ? .29 : /[mwMW%]/.test(c) ? .87 : /[A-Z0-9+−–<>]/.test(c) ? .68 : .56;
  }
  return ems;
}

function fit(value, size, width = 1080) {
  return Math.min(size, Math.floor(width / textWidth(value)));
}

function label(value, x, y, size, color = INK, anchor = 'start', weight = 700) {
  return `<text x="${x}" y="${y}" text-anchor="${anchor}" font-weight="${weight}" font-size="${size}" letter-spacing="${-size * .025}" fill="${color}">${escapeXml(value)}</text>`;
}

function signedColor(value) {
  return value > 0 ? GREEN : value < 0 ? RED : INK;
}

function breadth(story) {
  const { directions, period, note } = story;
  const up = directions.filter(d => d > 0).length;
  const down = directions.filter(d => d < 0).length;
  const count = Math.max(up, down);
  const summary = up === down
    ? label(count ? 'USD was mixed.' : 'USD was flat.', 60, 386, 106)
    : `<text x="60" y="386" font-weight="700" font-size="102" letter-spacing="-3" fill="${INK}">USD ${up > down ? 'rose' : 'fell'} against <tspan fill="${signedColor(up - down)}">${count === 6 ? 'all six' : count + ' of 6'}.</tspan></text>`;
  const name = 'USD · ' + period;
  const strip = indexCurrencies.map((code, i) => {
    const direction = directions[i];
    const color = signedColor(direction);
    const mark = direction === 0 ? 'M-12 0H12' : 'M0 16V-16M-12 -4L0 -16L12 -4';
    return `<g transform="translate(${371 + i * 133}, ${note ? 493 : 533})">
      <path d="${mark}" transform="scale(1 ${direction < 0 ? -1 : 1})" stroke="${color}" stroke-width="5" stroke-linecap="round" fill="none"/>
      ${label(code, 22, 14, 38, color)}
    </g>`;
  }).join('');
  return summary + label(name, 60, note ? 507 : 547, fit(name, 38, 273), SUBTLE, 'start', 500) + strip;
}

function arrow(x, y) {
  return `<path transform="translate(${x} ${y})" d="M-39 0H39M11 -28L39 0L11 28" stroke="${PEACH}" stroke-width="7" stroke-linecap="round" stroke-linejoin="round" fill="none"/>`;
}

function pair(story) {
  const print = story.type === 'print';
  const left = print ? story.forecast : story.leftValue;
  const right = print ? story.actual : story.rightValue;
  const leftWidth = textWidth(left);
  const rightWidth = textWidth(right);
  const size = Math.min(154, Math.floor(910 / (leftWidth + rightWidth)));
  const caption = (text, x, anchor) => label(text, x, 350, fit(text, 46, 507), SUBTLE, anchor, 500);
  const figure = (text, x, anchor, color) => {
    if (story.type === 'session' || story.type === 'reversal') {
      color = text.startsWith('+') ? GREEN : /^[−-]/.test(text) ? RED : INK;
    }
    return label(text, x, 459 + Math.round(.35 * size), size, color, anchor);
  };
  return caption(print ? 'Forecast' : story.leftLabel, 60, 'start') +
    caption(print ? 'First print' : story.rightLabel, 1140, 'end') +
    figure(left, 60, 'start', print ? SUBTLE : INK) +
    arrow(600 + (leftWidth - rightWidth) * size / 2, 459) +
    figure(right, 1140, 'end', INK);
}

function reversal({ before, after }) {
  const count = (n, x) => label(n + ' of 6', x, 465, 126, signedColor(n - 3), 'middle');
  return label('Currencies the dollar rose against', 60, 313, 44, SUBTLE, 'start', 500) +
    count(before, 270) + arrow(600, 423) + count(after, 930) +
    label('at 1 min', 270, 531, 42, SUBTLE, 'middle', 500) +
    label('at 15 min', 930, 531, 42, SUBTLE, 'middle', 500);
}

function history({ matched, total, lines, caption, note }) {
  const count = matched + ' of ' + total;
  const size = Math.min(...lines.map(line => fit(line, 53, 568)));
  return label(count, 60, 420, fit(count, 160, 470), PEACH) +
    lines.map((line, i) => label(line, 572, 350 + i * 62, size, INK, 'start', 500)).join('') +
    label(caption, 60, note ? 526 : 554, fit(caption, 41), SUBTLE, 'start', 500);
}

// Exact signed minute returns, including zero, scaled to the sparkline.
// The two clip rectangles split a segment at its actual zero crossing.
function trace(points, bottom) {
  const high = Math.max(0, ...points);
  const span = high - Math.min(0, ...points);
  const y = value => span ? bottom - 92 + (high - value) * 92 / span : bottom - 46;
  const zero = y(0);
  const line = points.map((value, i) => `${60 + i * 1080 / (points.length - 1)},${y(value).toFixed(2)}`).join(' ');
  const last = points.at(-1);
  return `<path d="M60 ${zero}h1080" stroke="${SUBTLE}" stroke-dasharray="10 10" stroke-opacity=".7" stroke-width="3"/>
    <clipPath id="above"><rect width="1200" height="${zero}"/></clipPath>
    <clipPath id="below"><rect y="${zero}" width="1200" height="${630 - zero}"/></clipPath>
    <g fill="none" stroke-width="7" stroke-linecap="round" stroke-linejoin="round">
      <polyline points="${line}" stroke="${span ? GREEN : INK}" clip-path="url(#above)"/>
      <polyline points="${line}" stroke="${span ? RED : INK}" clip-path="url(#below)"/>
    </g>
    <circle cx="1140" cy="${y(last)}" r="11" fill="${signedColor(last)}"/>`;
}

function move({ surprise, surpriseLabel, returnPct, period, path, note }) {
  const value = macroCardReturnText(returnPct);
  const size = Math.min(fit(surprise, 119, 493), fit(value, 119, 522));
  const spark = path?.length > 1 && path.every(Number.isFinite) ? trace(path, note ? 536 : 570) : '';
  const y = spark ? 357 : 400;
  const caption = 'PLXY · ' + period;
  return label(surprise, 60, y, size) +
    label(value, 1140, y, size, signedColor(returnPct), 'end') +
    label(surpriseLabel, 60, y + 59, fit(surpriseLabel, 43, 504), SUBTLE, 'start', 500) +
    label(caption, 1140, y + 59, fit(caption, 43, 520), SUBTLE, 'end', 500) + spark;
}

function storyBody(story) {
  switch (story.type) {
    case 'breadth': return breadth(story);
    case 'reversal': return 'leftValue' in story ? pair(story) : reversal(story);
    case 'history': return history(story);
    case 'move': return move(story);
    case 'print':
    case 'schedule':
    case 'session': return pair(story);
  }
}

function renderStory(data, embeddedStyle) {
  const { story } = data;
  const release = utc(data.effectiveAt);
  const date = release?.date ?? utc(data.sessionWindow?.startAt ?? data.originalScheduledAt)?.date;
  const testnet = /sepolia|testnet/i.test(data.networkName ?? '');
  const time = release && story.type === 'history' && release.time + ' UTC';
  const stamp = [testnet && 'Sepolia', date, time].filter(Boolean).join(' · ');
  const intro = story.type === 'breadth';
  const headline = label(story.headline, 60, story.type === 'move' ? 216 : 242,
    fit(story.headline, intro ? 58 : 66), INK, 'start', intro ? 500 : 700);
  return `<svg xmlns="http://www.w3.org/2000/svg" width="${MACRO_CARD_WIDTH}" height="${MACRO_CARD_HEIGHT}" viewBox="0 0 1200 630" role="img">
    <title>${escapeXml(macroCardText(data))}</title>
    <defs>${embeddedStyle}</defs>
    <rect width="1200" height="630" fill="#200b18"/>
    <g transform="translate(-18 -16) scale(1.4)">${renderBrandLockup()}</g>
    <text x="1140" y="86" text-anchor="end" fill="${SUBTLE}" font-family="${MONO_FONT}" font-size="34" font-weight="700">${escapeXml(stamp)}</text>
    <path d="M60 138H1140" stroke="${SUBTLE}" stroke-opacity=".28" stroke-width="2"/>
    <g font-family="${SANS_FONT}">
      ${headline}
      ${storyBody(story)}
      ${story.note ? label(story.note, 60, 592, fit(story.note, 34), SUBTLE, 'start', 500) : ''}
    </g>
  </svg>`;
}

function renderCard(data, embeddedStyle = '') {
  if (data.story) return renderStory(data, embeddedStyle);
  const { title, value, caption, stamp, accent } = cardFact(data);
  const testnet = /sepolia|testnet/i.test(data.networkName ?? '');
  const meta = [testnet && 'Sepolia', stamp].filter(Boolean).join('  ·  ');
  const size = Math.min(196, Math.floor(1660 / value.length));
  const titleSize = Math.min(50, Math.floor(1840 / Math.max(1, title.length)));
  const captionSize = Math.min(36, Math.floor(1870 / Math.max(1, caption.length)));
  const baseline = (title ? 315 : 275) + Math.round(size * .36);
  return `<svg xmlns="http://www.w3.org/2000/svg" width="${MACRO_CARD_WIDTH}" height="${MACRO_CARD_HEIGHT}" viewBox="0 0 1200 630" role="img">
    <title>${escapeXml(macroCardText(data))}</title>
    <defs>
      ${embeddedStyle}
      <radialGradient id="glow" cx=".5" cy=".58" r=".73">
        <stop stop-color="${accent}" stop-opacity=".09" />
        <stop offset="1" stop-color="${accent}" stop-opacity="0" />
      </radialGradient>
    </defs>
    <rect width="1200" height="630" fill="#200b18" />
    <rect width="1200" height="630" fill="url(#glow)" />
    ${renderBrandLockup()}
    <text x="1144" y="73" text-anchor="end" fill="#e0cfd7" font-family="${MONO_FONT}" font-size="21" font-weight="700">${escapeXml(meta)}</text>
    <g text-anchor="middle" font-family="${SANS_FONT}">
      <text x="600" y="193" font-size="${titleSize}" font-weight="700" fill="#fff5f9">${escapeXml(title)}</text>
      <text x="600" y="${baseline}" font-size="${size}" font-weight="700" letter-spacing="${-size * .045}" fill="${accent}">${escapeXml(value)}</text>
      <text x="600" y="${title ? 475 : 420}" font-size="${captionSize}" font-weight="500" fill="#e0cfd7">${escapeXml(caption)}</text>
    </g>
  </svg>`;
}

export function buildMacroMatrixCardSvg(data, embeddedStyle) {
  return renderCard(data, embeddedStyle);
}

export function buildMacroRecapCardSvg(data, embeddedStyle) {
  return renderCard(data, embeddedStyle);
}

export function buildMacroOgScheduleSvg(data) {
  return renderCard(data);
}
