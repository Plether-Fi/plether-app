// Offline, read-only candidate builder. Export the named worksheets in the
// vintage NIPA workbooks as tab-delimited text. Keep the table title, "Data
// published" date, Line header, line numbers and series codes.
import { readFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { priorMonth } from '../src/macro/report.ts';
import { previousQuarter } from '../src/macro/bea.ts';
import { matchesBeaEvent } from '../src/macro/beaValidation.ts';
import { reportIssue } from '../src/macro/reportValidation.ts';
import { loadMacroInputs, parseCliArgs } from './macro-io.mjs';

const pceLines = {
  goods: 2, durables: 3, vehicles: 4, furnishings: 5, recreationGoods: 6, otherDurables: 7, nondurables: 8,
  food: 9, clothing: 10, gasoline: 11, otherGoods: 12, services: 13, housingUtilities: 15, health: 16,
  transport: 17, recreation: 18, dining: 19, finance: 20, otherServices: 21, nonprofits: 22,
  energy: 27, housing: 29, coreServices: 28,
};
const gdpLines = {
  consumption: 2, goods: 3, durables: 4, nondurables: 5, services: 6, investment: 7, fixed: 8, business: 9,
  structures: 10, equipment: 11, intellectual: 12, residential: 13, inventories: 14, trade: 15,
  exports: 16, imports: 19, government: 22, federal: 23, defense: 24, nondefense: 25, state: 26,
};

function check(ok, message) {
  if (!ok) throw new Error(message);
}

export function readNipa(tsv, name, publishedAt, period) {
  const rows = tsv.split(/\r?\n/).map(line => line.split('\t').map(s => s.trim()));
  const date = new Date(publishedAt).toLocaleDateString('en-US', { dateStyle: 'long', timeZone: 'UTC' });
  const header = rows.find(row => row[0] === 'Line');
  const label = p => p.replace('-', name.endsWith('-M') ? 'M' : '');
  check(rows.some(row => row[0].startsWith('Table ' + name.slice(1, 2) + '.' + Number(name.slice(2, 4)) +
    (name.slice(4, 6) === '00' ? '' : '.' + Number(name.slice(4, 6))) + '. ')) &&
    rows.some(row => row[0] === 'Data published ' + date) && header?.filter(Boolean).at(-1) === label(period),
  'Wrong NIPA table, date or final period for ' + name + ' at ' + date);
  const lines = new Map();
  for (const row of rows) {
    if (!/^\d+$/.test(row[0])) continue;
    check(!lines.has(Number(row[0])), 'Duplicate NIPA line ' + row[0]);
    lines.set(Number(row[0]), row);
  }
  return (line, p = period, scale = 10, code) => {
    const row = lines.get(line);
    const column = header.indexOf(label(p));
    const cell = row?.[column]?.replaceAll(',', '').replace('−', '-');
    const value = Number(cell) * scale;
    check(column >= 3 && header.lastIndexOf(label(p)) === column && row?.[2] && (!code || row[2] === code) &&
      /^-?\d+(?:\.\d+)?$/.test(cell) && Math.abs(Math.round(value) - value) < 1e-7 &&
      Number.isSafeInteger(Math.round(value)), 'Invalid ' + name + ' line ' + line + ' for ' + p);
    return Math.round(value) || 0;
  };
}

function tables(dir, metadata) {
  return name => readNipa(readFileSync(join(dir, name + '.tsv'), 'utf8'), name, metadata.publishedAt, metadata.referencePeriod);
}

function change(now, prior) {
  check(prior > 0 && now > 0, 'Nonpositive NIPA level');
  return Math.round((now - prior) * 1000 / prior);
}

function readPce(load) {
  const income = load('T20600-M');
  const real = load('T20801-M');
  const price = load('T20807-M');
  const monthly = period => {
    const rate = (line, code) => change(income(line, period, 1, code), income(line, priorMonth(period), 1, code));
    return {
      headline: price(1, period, 10, 'DPCERGM'), core: price(25, period, 10, 'DPCCRGM'),
      spending: rate(29, 'DPCERC'), realSpending: real(1, period, 10, 'DPCERAM'),
      income: rate(1, 'A065RC'), disposable: income(41, period, 10, 'A067RCM'),
      realDisposable: income(43, period, 10, 'A067RM'), saving: income(35, period, 10, 'A072RC'),
    };
  };
  return { monthly, real, price };
}

export function pceCandidate(source, current, previousRelease, previous) {
  const period = source.referencePeriod;
  const { price, real, monthly } = readPce(tables(current, source));
  const earlier = readPce(tables(previous, previousRelease));
  const index = tables(current, source)('T20804-M');
  const effect = tables(current, source)('T20808-M');
  const annual = n => change(index(n, period, 1000), index(n, priorMonth(period, 12), 1000));
  const components = Object.fromEntries(Object.entries(pceLines).map(([id, n]) => [id, {
    price: price(n), effect: effect(n, period, 100), real: real(n),
  }]));
  const revisions = [1, 2, 3].map(offset => {
    const month = priorMonth(period, offset);
    return { period: month, before: earlier.monthly(month), after: monthly(month) };
  });
  return { ...source, kind: 'pce', ...monthly(period), annual: annual(1), coreAnnual: annual(25),
    components, previousRelease, revisions };
}

export function gdpCandidate(source, current, estimate, demand, prior) {
  const load = tables(current, source);
  const contribution = load('T10102-Q');
  const prices = load('T10107-Q');
  const pce = load('T20307-Q');
  const period = source.referencePeriod;
  const contributions = Object.fromEntries(Object.entries(gdpLines).map(([id, n]) => [id, contribution(n, period, 100)]));
  const previousEstimate = estimate === 'advance' ? null : earlierEstimate(prior);
  return { ...source, kind: 'gdp', estimate, headline: contribution(1, period, 10, 'A191RL'),
    priorQuarter: contribution(1, previousQuarter(period), 10, 'A191RL'), demand, prices: prices(1, period, 10, 'A191RV'),
    pce: pce(1, period, 10, 'DPCERV'), corePce: pce(25, period, 10, 'DPCCRV'), contributions, previousEstimate };
}

function earlierEstimate(prior) {
  check(prior?.kind === 'gdp', 'Missing preceding GDP estimate');
  const { referencePeriod, publishedAt, sourceUrl, estimate, headline, demand, prices, pce, corePce, contributions } = prior;
  return { referencePeriod, publishedAt, sourceUrl, estimate, headline, demand, prices, pce, corePce, contributions };
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  const { events } = loadMacroInputs();
  const event = events.events.find(e => e.slug === flags.get('slug'));
  const actual = event?.values.firstActual;
  check(actual && ['pce', 'gdp'].includes(event.catalyst), 'Supply a released BEA --slug');
  const current = flags.get('tables');
  const { publishedAt, capturedAt, verifiedAt, sourceUrl } = actual;
  const source = { schemaVersion: 1, referencePeriod: event.referencePeriod, publishedAt, capturedAt, verifiedAt, sourceUrl };
  const prior = events.events.find(e => e.catalyst === event.catalyst &&
    e.values.report?.publishedAt === event.values.previousAsKnown?.publishedAt)?.values.report;
  check(current, 'Supply a --tables directory for this release');
  const previous = event.values.previousAsKnown;
  if (event.catalyst === 'pce') {
    check(previous?.publishedAt && previous.sourceUrl && flags.get('previous'), 'Supply the dated prior PCE source and --previous tables');
  } else {
    check(/^-?\d+$/.test(flags.get('demand-tenths')), 'Supply --demand-tenths from the GDP release');
  }
  const report = event.catalyst === 'pce'
    ? pceCandidate(source, current, { referencePeriod: priorMonth(event.referencePeriod), sourceUrl: previous.sourceUrl,
      publishedAt: previous.publishedAt }, flags.get('previous'))
    : gdpCandidate(source, current, event.gdpEstimate, Number(flags.get('demand-tenths')), prior);
  const problem = reportIssue(report, { catalyst: event.catalyst, referencePeriod: event.referencePeriod,
    effectiveAt: event.effectiveAt, actual: actual.scaledInt, asOf: events.asOf });
  check(!problem, problem);
  check(matchesBeaEvent(report, event), 'Report differs from the dated values in the catalog');
  console.log(JSON.stringify(report, null, 2));
}
