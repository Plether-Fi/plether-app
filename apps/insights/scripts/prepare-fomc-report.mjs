// Offline conversion of reviewed Fed material. No downloads or catalog writes.
import { readFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { fedSource } from '../src/macro/fomc.ts';
import { validSep } from '../src/macro/fomcValidation.ts';
import { reportIssue } from '../src/macro/reportValidation.ts';
import { MACRO_DATA_DIR, parseCliArgs } from './macro-io.mjs';

function requireValue(ok, message) {
  if (!ok) throw new Error(message);
}

function decimal(text, precision) {
  const match = /^(-?\d+)\.(\d+)$/.exec(text);
  requireValue(match?.[2].length === precision, 'Incorrect SEP precision or missing value: ' + text);
  return Number(match[1] + match[2]);
}

function band(text) {
  const [a, b = a, ...extra] = text.split('–');
  requireValue(!extra.length, 'Invalid SEP range.');
  return [decimal(a, 1), decimal(b, 1)];
}

// A single vintage per file. Figure 3 has two vintages interleaved in the
// source and September introduces a new projection year with no prior column.
export function readSep(text, publishedAt) {
  const rows = text.split(/\r?\n/).filter(line => line.trim()).map(line => line.split('\t').map(cell => cell.trim()));
  const [heading, ...years] = rows.shift() ?? [];
  requireValue(heading === 'Table 1' && years.at(-1) === 'longer' && new Set(years).size === years.length, 'Missing SEP header.');
  const horizons = Object.fromEntries(years.map(year => [year, { dots: [], distribution: {} }]));
  const measures = ['gdp', 'unemployment', 'pce', 'core'];
  for (const id of [...measures, 'funds']) {
    const [label, ...cells] = rows.shift() ?? [];
    requireValue(label === id && cells.length === years.length * 3, 'Check Table 1 row ' + id);
    years.forEach((y, i) => {
      const [median, central, range] = [cells[i], cells[i + years.length], cells[i + 2 * years.length]];
      if (id === 'core' && y === 'longer') {
        requireValue([median, central, range].every(v => v === 'NA'), 'Core PCE has no longer-run projections.');
        horizons[y].core = null;
        horizons[y].distribution.core = null;
      } else {
        horizons[y][id] = [decimal(median, 1), ...band(central), ...band(range)];
      }
    });
  }
  for (const [index, id] of ['funds', ...measures].entries()) {
    const title = index === 0 ? 'Figure 2' : 'Figure 3.' + 'ABCD'[index - 1];
    const expected = id === 'core' ? years.slice(0, -1) : years;
    const cols = rows.shift();
    requireValue(cols?.join() === [title, ...expected].join(), 'Incorrect years for ' + title);
    let last = index ? -Infinity : Infinity;
    while (rows.length && !rows[0][0].startsWith('Figure')) {
      const [level, ...counts] = rows.shift();
      requireValue(counts.length === expected.length && counts.every(v => /^\d+$/.test(v)), 'Check counts in ' + title);
      const [a, b] = index ? band(level.replace(/(\d)-/, '$1–')) : [decimal(level, 3)];
      requireValue(index ? b === a + 1 && a > last + 1 : a % 125 === 0 && a < last, 'Invalid level in ' + title);
      last = a;
      expected.forEach((year, i) => {
        if (Number(counts[i]) === 0) return;
        const h = horizons[year];
        const point = [a, Number(counts[i])];
        if (index === 0) h.dots.unshift(point);
        else (h.distribution[id] ??= []).push(point);
      });
    }
  }
  const projections = { publishedAt, sourceUrl: fedSource(publishedAt, 'projections'), horizons };
  requireValue(!rows.length && validSep(projections), 'Check SEP dots, distributions, year coverage and Table 1 ranges.');
  return projections;
}

function rate(raw) {
  const fraction = /^(\d+)-(\d+)\/(\d+)$/.exec(raw);
  if (fraction) return Number(fraction[1]) * 100 + 100 * Number(fraction[2]) / Number(fraction[3]);
  requireValue(/^\d+(?:\.\d{1,2})?$/.test(raw), 'Invalid Fed rate ' + raw);
  return Math.round(Number(raw) * 100);
}

function range(text) {
  const match = /target range (?:for the federal funds rate (?:by [\d/]+ percentage point )?(?:at|to)|of) ([\d./-]+) to ([\d./-]+) percent/i.exec(text);
  requireValue(match, 'Missing federal funds target range.');
  return [rate(match[1]), rate(match[2])];
}

const normalize = text => text.replace(/[‑–−]/g, '-').replace(/\s+/g, ' ').trim();

function checkVote(statement, vote) {
  const { inFavor, dissenters, supporters } = vote;
  const tally = /by a (\d+)\s*-\s*(\d+) vote/i.exec(statement);
  const names = /Voting for (?:the monetary policy|this) action (?:were|was) (.*?)(?:\. Voting against|\. For media|\.$)/i.exec(statement);
  if (tally) requireValue(Number(tally[1]) === inFavor && Number(tally[2]) === dissenters.length, 'FOMC vote tally mismatch.');
  else requireValue(names && supporters, 'Statement needs a roll call or a vote tally.');
  if (supporters) {
    const list = names?.[1].replace(/, (?:Vice )?Chair/g, '').split(/; (?:and )?/);
    requireValue(list?.length === supporters.length && supporters.every(name => list.includes(name)), 'FOMC supporters mismatch.');
  }
  const opposition = statement.split(/Voting against (?:the monetary policy|this) action (?:were|was) /i)[1];
  requireValue(!!opposition === !!dissenters.length, 'Check named dissents.');
  if (!opposition) return;
  const remaining = new Set(dissenters.map(d => d.name));
  for (const group of opposition.split(/; (?:and )?/)) {
    const [names, explanation] = group.split(', who ');
    requireValue(explanation, 'Check the dissent explanation.');
    const move = /preferred to (lower|raise) the target range .*? by (\d+)\/(\d+) percentage point/.exec(explanation);
    const wording = /supported maintaining the target range .*? but did not support/.test(explanation);
    requireValue(move || wording, 'Unrecognized dissent reason. Review the statement.');
    const bp = wording ? 0 : (move[1] === 'lower' ? -100 : 100) * Number(move[2]) / Number(move[3]);
    for (const name of names.split(/, (?:and )?| and /)) {
      const d = dissenters.find(row => row.name === name);
      requireValue(remaining.delete(name) && d.preferredChangeBp === bp && d.reason === (wording ? 'guidance' : 'rate'),
        'Check the preferred rate change or wording dissent for ' + name);
    }
  }
  requireValue(remaining.size === 0, 'Unknown voter in review.');
}

export function prepareFomcReport({ event, review, statement, implementation, sep, now = new Date().toISOString() }) {
  requireValue(event?.catalyst === 'fomc' && event.schedulingStatus === 'released' && event.values.firstActual &&
    event.values.previousAsKnown, 'A published FOMC first actual and previous upper bound are required.');
  const { effectiveAt: publishedAt, referencePeriod } = event;
  const words = normalize(statement);
  const ops = normalize(implementation);
  const [lower, headline] = range(words);
  const [opLower, opUpper] = range(ops);
  requireValue(lower === opLower && headline === opUpper, 'Target differs from implementation note.');
  const released = new Date(publishedAt);
  const date = released.toLocaleDateString('en-US', { dateStyle: 'long', timeZone: 'UTC' });
  const time = /For release at (\d+):(\d\d) ([ap])\.m\. E([SD])T/.exec(words);
  requireValue(words.replace(/\b0(\d),/g, '$1,').includes(date) && ops.includes(date) && time &&
    (Number(time[1]) % 12 + (time[3] === 'p' ? 12 : 0) + (time[4] === 'S' ? 5 : 4)) === released.getUTCHours() &&
    Number(time[2]) === released.getUTCMinutes(), 'Check statement publication date and time.');
  checkVote(words, review.vote);

  const reserve = /voted (unanimously )?to .*?reserve balances (?:at|to) ([\d.]+) percent, effective ([A-Za-z]+ \d+, \d{4})/.exec(ops);
  const primary = /voted (unanimously )?to approve [^.]*primary credit rate (?:at the existing level of|to) ([\d.]+) percent(?:, effective ([A-Za-z]+ \d+, \d{4}))?/.exec(ops);
  const repo = /standing overnight repurchase agreement operations at a rate of ([\d.]+) percent/.exec(ops);
  const reverse = /overnight reverse repurchase agreement operations at an offering rate of ([\d.]+) percent and with a per-counterparty limit of \$(\d+) billion/.exec(ops);
  requireValue(reserve && primary && (!primary[3] || primary[3] === reserve[3]) && repo && reverse &&
    ops.includes('Effective ' + reserve[3] + ', the Federal Open Market Committee'),
    'Check Board votes, effective dates and facility terms.');
  requireValue(reserve[1] && primary[1], 'A split Board vote requires separate review.');
  requireValue(!!sep === event.projectionsScheduled, 'Check SEP against the meeting calendar.');
  const { capturedAt, verifiedAt, sourceUrl, previousLower, takeaway, topics, vote, minutes, conference, purchases, reinvestment } = review;
  const report = {
    schemaVersion: 1, kind: 'fomc', publishedAt, referencePeriod, sourceUrl, capturedAt, verifiedAt,
    headline, lower, previousUpper: event.values.previousAsKnown.scaledInt, previousLower, takeaway, topics, vote,
    implementation: {
      sourceUrl: fedSource(publishedAt, 'implementation'),
      effectiveOn: new Date(reserve[3] + ' UTC').toISOString().slice(0, 10),
      reserveInterest: rate(reserve[2]), standingRepo: rate(repo[1]), reverseRepo: rate(reverse[1]),
      reverseRepoLimitBn: Number(reverse[2]), primaryCredit: rate(primary[2]),
      reserveVote: 'unanimous', creditVote: 'unanimous', purchases, reinvestment,
    },
    ...(sep && { projections: readSep(sep, publishedAt) }),
    ...(conference && { conference }), ...(minutes && { minutes }),
  };
  const problem = reportIssue(report, { catalyst: 'fomc', effectiveAt: publishedAt, referencePeriod,
    actual: event.values.firstActual.scaledInt, asOf: now });
  if (problem) throw new Error(problem);
  return report;
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  for (const key of ['slug', 'review', 'statement', 'implementation']) {
    if (typeof flags.get(key) !== 'string') throw new Error('Missing --' + key);
  }
  const read = path => readFileSync(path, 'utf8');
  const catalog = JSON.parse(read(join(flags.get('data-dir') ?? MACRO_DATA_DIR, 'events.json')));
  const candidate = prepareFomcReport({
    event: catalog.events.find(row => row.slug === flags.get('slug')),
    review: JSON.parse(read(flags.get('review'))),
    statement: read(flags.get('statement')), implementation: read(flags.get('implementation')),
    sep: flags.has('sep') ? read(flags.get('sep')) : undefined,
  });
  process.stdout.write(JSON.stringify(candidate, null, 2) + '\n');
}
