// Offline conversion of saved ECB decisions and reviewed staff tables.
// Reads a released event and prints a candidate, without changing the catalog.
import { readFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { projectionMeasures, scenarioMeasures, scenarioNames } from '../src/macro/ecb.ts';
import { matchesEcbEvent, validEcbProjections } from '../src/macro/ecbValidation.ts';
import { reportIssue } from '../src/macro/reportValidation.ts';
import { MACRO_DATA_DIR, parseCliArgs } from './macro-io.mjs';

function check(ok, message) {
  if (!ok) throw new Error(message);
}

function decimal(text, precision) {
  const match = /^(-?\d+)\.(\d+)$/.exec(text.replace('−', '-'));
  check(match?.[2].length === precision, 'Incorrect ECB precision or missing value: ' + text);
  return Number(match[1] + match[2]);
}

// Each row contains levels from one edition. Exclude historical outturns,
// revision columns and earlier cut-offs published alongside the final baseline.
export function readProjections(tsv, publishedAt, metadata) {
  const rows = tsv.split(/\r?\n/).filter(line => line.trim()).map(line => line.split('\t').map(cell => cell.trim()));
  const [label, ...years] = rows.shift() ?? [];
  check(label === 'Projections' && years.every((y, i) => y === String(Number(publishedAt.slice(0, 4)) + i)),
    'Expected calendar years beginning with the year of publication.');
  const horizons = Object.fromEntries(years.map(year => [year, {}]));
  const seen = new Set();
  for (const [key, ...cells] of rows) {
    check(!seen.has(key) && cells.length === years.length, 'Duplicate or incomplete ECB row: ' + key);
    seen.add(key);
    if (Object.hasOwn(projectionMeasures, key)) {
      years.forEach((y, i) => {
        horizons[y][key] = cells[i] === 'NA' ? null : decimal(cells[i], key === 'usd' ? 2 : 1);
      });
    } else {
      const [scenario, measure, ...extra] = key.split('.');
      check(Object.hasOwn(scenarioNames, scenario) && scenarioMeasures.includes(measure) && !extra.length,
        'Unknown ECB projection: ' + key);
      years.forEach((y, i) => {
        if (cells[i] === 'NA') return;
        const paths = horizons[y].scenarios ??= {};
        const path = paths[scenario] ??= {};
        path[measure] = decimal(cells[i], 1);
      });
    }
  }
  const projections = { releasedOn: publishedAt.slice(0, 10), sourceUrl: metadata?.sourceUrl,
    assumptionsAsOf: metadata?.assumptionsAsOf, horizons, scenarioNote: metadata?.scenarioNote };
  check(validEcbProjections(projections), 'Invalid ECB projections, years, sources or incomplete scenarios.');
  return projections;
}

const day = new Intl.DateTimeFormat('en-GB', { dateStyle: 'long', timeZone: 'Europe/Berlin' });
const clock = new Intl.DateTimeFormat('en-GB', { timeStyle: 'short', timeZone: 'Europe/Berlin' });

export function prepareEcbReport({ event, decision, review, projections, now = new Date().toISOString() }) {
  check(event?.catalyst === 'ecb' && event.schedulingStatus === 'released' && event.effectiveAt &&
    event.values.firstActual && event.values.previousAsKnown, 'Verify the ECB deposit rate and preceding decision first.');
  const { effectiveAt: publishedAt, referencePeriod } = event;
  const { sourceUrl, capturedAt, verifiedAt, previous, takeaway, topics, briefing, account, nearby } = review;
  const words = decision.replace(/\s+/g, ' ').trim();
  const when = new Date(publishedAt);
  check(words.includes('Monetary policy decisions ' + day.format(when) + ' ') &&
    clock.format(when) === '14:15' && words.includes('press conference starting at 14:45'),
    'Check ECB publication date, local announcement time and press conference.');
  const rates = /interest rates on the deposit facility, the main refinancing operations and the marginal lending facility will (remain unchanged at|be increased to|be decreased to|be reduced to) ([-−\d.]+)%, ([-−\d.]+)% and ([-−\d.]+)% respectively(?:, with effect from (\d{1,2} [A-Za-z]+ \d{4}))?\./.exec(words);
  check(rates && previous, 'Check all three ECB policy rates and the preceding decision.');
  const [headline, refinancing, lending] = rates.slice(2, 5).map(value => decimal(value, 2));
  const held = rates[1] === 'remain unchanged at';
  const sign = held ? 0 : rates[1] === 'be increased to' ? 1 : -1;
  const moves = [headline - previous.headline, refinancing - previous.refinancing, lending - previous.lending];
  check(held === !rates[5] && moves.every(move => Math.sign(move) === sign),
    'Check effective date and direction of all three ECB changes.');
  const announced = /(?:raise|lower|cut|reduce) the three key ECB interest rates by (\d+) basis points/.exec(words);
  if (announced) check(moves.every(move => Math.abs(move) === Number(announced[1])),
    'The three ECB rates do not match the announced change.');
  const effectiveOn = held ? previous.effectiveOn : new Date(rates[5] + ' UTC').toISOString().slice(0, 10);
  check(held || day.format(new Date(effectiveOn)) === rates[5], 'Invalid ECB effective date.');
  check(!!projections === !!review.projections, 'Check projection metadata and table.');
  const report = {
    schemaVersion: 1, kind: 'ecb', publishedAt, referencePeriod, sourceUrl, capturedAt, verifiedAt,
    headline, refinancing, lending, effectiveOn, previous, takeaway, topics,
    ...(projections && { projections: readProjections(projections, publishedAt, review.projections) }),
    ...(briefing && { briefing }), ...(account && { account }), ...(nearby && { nearby }),
  };
  const problem = reportIssue(report, { catalyst: 'ecb', effectiveAt: publishedAt, referencePeriod,
    actual: event.values.firstActual.scaledInt, asOf: now });
  if (problem) throw new Error(problem);
  check(matchesEcbEvent(report, event), 'Check the prior ECB rate, policy action and meeting calendar.');
  return report;
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  for (const key of ['slug', 'review', 'decision']) {
    if (typeof flags.get(key) !== 'string') throw new Error('Missing --' + key);
  }
  const read = path => readFileSync(path, 'utf8');
  const catalog = JSON.parse(read(join(flags.get('data-dir') ?? MACRO_DATA_DIR, 'events.json')));
  const candidate = prepareEcbReport({
    event: catalog.events.find(row => row.slug === flags.get('slug')),
    decision: read(flags.get('decision')), review: JSON.parse(read(flags.get('review'))),
    projections: flags.has('projections') ? read(flags.get('projections')) : undefined,
  });
  process.stdout.write(JSON.stringify(candidate, null, 2) + '\n');
}
