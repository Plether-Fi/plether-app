import { fit, frame, GREEN, INK, ORANGE_SUBTLE, PEACH, PLUM, RED, signedColor, SUBTLE, textWidth, utc } from '../share/frame.ts';
import { createCardLayout } from '../share/layout.ts';
export { escapeXml } from '../share/frame.ts';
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

export function macroCardReturnText(value) {
  if (!Number.isFinite(value)) return '—';
  const magnitude = Math.abs(value);
  if (magnitude === 0) return '0.00%';
  const sign = value > 0 ? '+' : '−';
  if (magnitude < 0.0005) return sign + '<0.001%';
  return sign + magnitude.toFixed(magnitude < 0.005 ? 3 : 2) + '%';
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
    if (data.reactionUnavailable) {
      const caption = 'Past release · PLXY reaction unavailable';
      return { title, value, caption, stamp: release.date, accent: PEACH };
    }
    return { title, value, caption: 'Scheduled release', stamp: release.date, accent: PEACH, summary: 'Scheduled release ' + value };
  }
  return { title, value: 'Time pending', caption: 'Release time to be confirmed', stamp: '', accent: PEACH };
}

export function macroCardText(data) {
  if (data.story) return data.story.text;
  const { title, value, caption, stamp, summary } = cardFact(data);
  return [title, stamp, summary || [value, caption].filter(Boolean).join(' · ')].filter(Boolean).join(' · ');
}

function breadth(story, { highlights, label }) {
  const { directions, period, note } = story;
  const up = directions.filter(d => d > 0).length;
  const down = directions.filter(d => d < 0).length;
  const count = Math.max(up, down);
  const directionText = up > down ? 'rose' : 'fell';
  const countText = count === 6 ? 'all six' : count + ' of 6';
  const statement = `USD ${directionText} against ${countText}.`;
  const summary = up === down
    ? label(count ? 'USD was mixed.' : 'USD was flat.', 60, 386, 106)
    : highlights ? label(statement, 60, 386, fit(statement, 102), signedColor(up - down))
    : `<text x="60" y="386" font-weight="700" font-size="102" letter-spacing="-3" fill="${INK}">USD ${directionText} against <tspan fill="${signedColor(up - down)}">${countText}.</tspan></text>`;
  const name = period === 'Tokyo session' ? period : 'USD · ' + period;
  const strip = indexCurrencies.map((code, i) => {
    const direction = directions[i];
    const color = highlights ? PLUM : signedColor(direction);
    const background = highlights && direction
      ? `<rect x="-22" y="-30" width="124" height="60" fill="${signedColor(direction)}"/>` : '';
    const offset = highlights ? 'translate(-2 0) ' : '';
    const mark = direction === 0 ? 'M-12 0H12' : 'M0 16V-16M-12 -4L0 -16L12 -4';
    return `<g transform="translate(${371 + i * 133}, ${note ? 493 : 533})">
      ${background}<path d="${mark}" transform="${offset}scale(1 ${direction < 0 ? -1 : 1})" stroke="${color}" stroke-width="5" stroke-linecap="round" fill="none"/>
      ${label(code, highlights ? 17 : 22, 14, 38, highlights ? INK : color)}
    </g>`;
  }).join('');
  return summary + label(name, 60, note ? 507 : 547, fit(name, 38, 283), SUBTLE, 'start', 500) + strip;
}

function pair(story, { label, arrow }) {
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
    (story.type === 'joint' ? '' : arrow(600 + (leftWidth - rightWidth) * size / 2, 459)) +
    figure(right, 1140, 'end', INK);
}

function reversal({ before, after }, { label, arrow }) {
  const count = (n, x) => label(n + ' of 6', x, 465, 126, signedColor(n - 3), 'middle');
  return label('Currencies the dollar rose against', 60, 313, 44, SUBTLE, 'start', 500) +
    count(before, 270) + arrow(600, 423) + count(after, 930) +
    label('at 1 min', 270, 531, 42, SUBTLE, 'middle', 500) +
    label('at 15 min', 930, 531, 42, SUBTLE, 'middle', 500);
}

function history({ matched, total, lines, caption, note }, { label }) {
  const count = matched + ' of ' + total;
  const size = Math.min(...lines.map(line => fit(line, 53, 568)));
  return label(count, 60, 420, fit(count, 160, 470), PEACH) +
    lines.map((line, i) => label(line, 572, 350 + i * 62, size, INK, 'start', 500)).join('') +
    label(caption, 60, note ? 526 : 554, fit(caption, 41), SUBTLE, 'start', 500);
}

// Exact signed minute returns, including zero, scaled to the sparkline.
// The two clip rectangles split a segment at its actual zero crossing.
function trace(points, bottom, highlights) {
  const high = Math.max(0, ...points);
  const span = high - Math.min(0, ...points);
  const y = value => span ? bottom - 92 + (high - value) * 92 / span : bottom - 46;
  const zero = y(0);
  const line = points.map((value, i) => `${60 + i * 1080 / (points.length - 1)},${y(value).toFixed(2)}`).join(' ');
  const last = points.at(-1);
  const gain = highlights ? '#00372d' : GREEN;
  const loss = highlights ? '#610525' : RED;
  const neutral = highlights ? PLUM : INK;
  return `<path d="M60 ${zero}h1080" stroke="${highlights ? ORANGE_SUBTLE : SUBTLE}" stroke-dasharray="10 10" stroke-opacity=".7" stroke-width="3"/>
    <clipPath id="above"><rect width="1200" height="${zero}"/></clipPath>
    <clipPath id="below"><rect y="${zero}" width="1200" height="${630 - zero}"/></clipPath>
    <g fill="none" stroke-width="7" stroke-linecap="round" stroke-linejoin="round">
      <polyline points="${line}" stroke="${span ? gain : neutral}" clip-path="url(#above)"/>
      <polyline points="${line}" stroke="${span ? loss : neutral}" clip-path="url(#below)"/>
    </g>
    <circle cx="1140" cy="${y(last)}" r="11" fill="${last > 0 ? gain : last < 0 ? loss : neutral}"/>`;
}

function move(story, { label, highlights }) {
  const { returnPct, period, path, note } = story;
  const print = story.firstPrint ?? story.surprise;
  const printLabel = story.firstPrintLabel ?? story.surpriseLabel;
  const value = macroCardReturnText(returnPct);
  const size = Math.min(fit(print, 119, 493), fit(value, 119, 522));
  const spark = path?.length > 1 && path.every(Number.isFinite) ? trace(path, note ? 536 : 570, highlights) : '';
  const y = spark ? 349 : 389;
  const caption = 'PLXY · ' + period;
  const captionY = y + (highlights ? 65 : 70);
  return label(print, 60, y, size) +
    label(value, 1140, y, size, signedColor(returnPct), 'end') +
    label(printLabel, 60, captionY, fit(printLabel, 43, 504), SUBTLE, 'start', 500) +
    label(caption, 1140, captionY, fit(caption, 43, 520), SUBTLE, 'end', 500) + spark;
}

function storyBody(story, layout) {
  switch (story.type) {
    case 'breadth': return breadth(story, layout);
    case 'reversal': return 'leftValue' in story ? pair(story, layout) : reversal(story, layout);
    case 'history': return history(story, layout);
    case 'move': return move(story, layout);
    case 'print':
    case 'joint':
    case 'schedule':
    case 'session': return pair(story, layout);
  }
}

function renderStory(data, embeddedStyle, style, layout) {
  const { label, highlights } = layout;
  const { story } = data;
  const release = utc(data.effectiveAt);
  const date = release?.date ?? utc(data.sessionWindow?.startAt ?? data.originalScheduledAt)?.date;
  const testnet = /sepolia|testnet/i.test(data.networkName ?? '');
  const time = release && story.type === 'history' && release.time + ' UTC';
  const stamp = [testnet && 'Sepolia', date, time].filter(Boolean).join(testnet ? ' ' : ' · ');
  const intro = story.type === 'breadth';
  const headline = label(story.headline, 60, story.type === 'move' ? (highlights ? 208 : 216) : 242,
    fit(story.headline, intro ? 58 : 66), INK, 'start', intro ? 500 : 700);
  return frame('Macro', stamp, macroCardText(data), headline + storyBody(story, layout) +
    (story.note ? label(story.note, 60, 592, fit(story.note, 38), SUBTLE, 'start', 500) : ''), embeddedStyle, style);
}

function renderCard(data, embeddedStyle = '', style) {
  const layout = createCardLayout(style);
  if (data.story) return renderStory(data, embeddedStyle, style, layout);
  const { label } = layout;
  const { title, value, caption, stamp, accent } = cardFact(data);
  const testnet = /sepolia|testnet/i.test(data.networkName ?? '');
  const meta = testnet ? ('Sepolia ' + stamp.replace(' · ', ' ')).trim() : stamp;
  const size = fit(value, 160);
  const titleLine = title ? label(title, 60, 232, fit(title, 66)) : '';
  return frame('Macro', meta, macroCardText(data), titleLine +
    label(value, 60, 353 + Math.round(size * .36), size, accent) +
    label(caption, 60, 546, fit(caption, 48), SUBTLE, 'start', 500), embeddedStyle, style);
}

export function buildMacroMatrixCardSvg(data, embeddedStyle, style) {
  return renderCard(data, embeddedStyle, style);
}

export function buildMacroRecapCardSvg(data, embeddedStyle, style) {
  return renderCard(data, embeddedStyle, style);
}

export function buildMacroOgScheduleSvg(data, style) {
  return renderCard(data, '', style);
}
