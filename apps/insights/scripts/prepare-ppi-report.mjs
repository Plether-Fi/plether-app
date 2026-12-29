// Offline candidate builder. Copy the two dated BLS editions as text, keeping
// group/item codes and footnotes. No network access or changes to the catalog.
import { readFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { MACRO_DATA_DIR, parseCliArgs } from './macro-io.mjs';
import {
  finalDemand, finalDetails, finalExclusions, intermediateDemand, inputDetails, producerProducts, revisionSeries,
} from '../src/macro/ppi.ts';
import { priorMonth } from '../src/macro/report.ts';
import { reportIssue } from '../src/macro/reportValidation.ts';

const months = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
const parentCodes = { ...finalDetails.goods, ...finalDetails.services };
const flatten = groups => Object.assign({}, ...Object.values(groups));

// Preserve the literal precision of BLS rates and weights. Empty cells,
// dashes, footnotes in numeric fields and shifted columns must fail closed.
function scaled(text, digits = 1) {
  if (typeof text !== 'string' || !/^[+−-]?\d+\.\d+$/.test(text) || text.split('.')[1].length !== digits) {
    throw new Error('Expected a published decimal, received ' + JSON.stringify(text));
  }
  return Number(text.replace('−', '-').replace('.', '')) || 0;
}

function readTables(text) {
  let table;
  let parent;
  let year;
  const monthly = new Map();
  const indexes = new Map();
  const categories = new Map();
  const products = new Map();
  for (const line of text.split(/\r?\n/)) {
    const title = /^Table ([A-Z]|\d+)(?:\.|\s|$)/.exec(line.trim());
    if (title) {
      table = title[1];
      continue;
    }
    const cells = line.split(/\t|\|/).map(cell => cell.trim());
    const [label, group, item] = cells;
    if (table === 'A') {
      if (/^\d{4}$/.test(label)) year = label;
      const month = months.indexOf(label.slice(0, 3)) + 1;
      if (!month || cells.length !== 13) continue;
      const period = year + '-' + String(month).padStart(2, '0');
      if (!year || monthly.has(period)) throw new Error('Missing year or duplicate Table A month ' + period);
      const values = Object.keys(revisionSeries).map((id, i) => [id, scaled(cells[i + 1])]);
      monthly.set(period, { rates: Object.fromEntries(values), annual: scaled(cells[11]), exclusionAnnual: scaled(cells[12]) });
    } else if (table === '1' && /^(FD|ID\d+)$/.test(group) && cells.length === 10) {
      const code = group + item;
      if (indexes.has(code)) throw new Error('Duplicate Table 1 code ' + code);
      indexes.set(code, cells);
    } else if (table === '2' && cells.length === 9) {
      if (group === 'FD' || group?.startsWith('ID')) {
        parent = group + item;
        if (group === 'FD') categories.set(parent, cells);
      } else if (parent?.startsWith('FD') && /^\d+$/.test(group)) {
        const code = parent + '/' + group + item;
        if (products.has(code)) throw new Error('Duplicate Table 2 code ' + code);
        products.set(code, cells);
      }
    }
  }
  return { monthly, indexes, categories, products };
}

function checkMonths(table, end) {
  if (table.size !== 13 || !/^\d{4}-(0[1-9]|1[0-2])$/.test(end) ||
      [...table.keys()].some((period, i) => period !== priorMonth(end, 12 - i))) {
    throw new Error('Expected 13 consecutive Table A months ending in ' + end);
  }
}

function lookup(table, code) {
  const cells = table.get(code);
  if (!cells) throw new Error('Missing BLS row ' + code + '. Preserve leading zeros in commodity codes.');
  return cells;
}

export function preparePpiReport({ event, review, current, previous, now = new Date().toISOString() }) {
  if (event?.catalyst !== 'ppi' || event.schedulingStatus !== 'released' || !event.values.firstActual) {
    throw new Error('A published PPI first actual is required.');
  }
  const { referencePeriod, effectiveAt } = event;
  const { capturedAt, verifiedAt, sourceUrl, weightsAsOf, drivers, previousRelease, note } = review;
  const { monthly, indexes, categories, products } = readTables(current);
  const prior = readTables(previous).monthly;
  checkMonths(monthly, referencePeriod);
  checkMonths(prior, previousRelease.referencePeriod);

  // The final five monthly columns of Table 1 overlap Table A.
  for (const [id, [code]] of Object.entries(revisionSeries)) {
    const cells = lookup(indexes, code);
    for (let lag = 0; lag < 5; lag++) {
      const period = priorMonth(referencePeriod, lag);
      if (scaled(cells[9 - lag]) !== monthly.get(period).rates[id]) {
        throw new Error('Table A and Table 1 disagree for ' + period + ' ' + code);
      }
    }
  }
  const { rates, annual, exclusionAnnual } = monthly.get(referencePeriod);
  if (scaled(lookup(indexes, 'FD4')[4]) !== annual || scaled(lookup(indexes, 'FD49116')[4]) !== exclusionAnnual) {
    throw new Error('Annual rates differ between Table A and Table 1.');
  }
  for (const [code] of Object.values(parentCodes)) {
    const category = lookup(categories, code);
    const index = lookup(indexes, code);
    if (category.slice(3).some((cell, i) => scaled(cell) !== scaled(index[i + 4]))) {
      throw new Error('Table 1 and Table 2 disagree for ' + code);
    }
  }

  const mapRows = (group, table, parent) => Object.fromEntries(Object.entries(group).map(([id, [code]]) => {
    const cells = lookup(parent ? products : indexes, parent ? parent + '/' + code : code);
    const value = { monthly: scaled(cells.at(-1)), annual: scaled(cells.at(-6)) };
    if (table === 'final') value.weight = scaled(cells[3], 3);
    if (parent) value.adjustment = /\(2\)$/.test(cells[0]) ? 'NSA' : 'SA';
    return [id, value];
  }));
  const selected = Object.assign({}, ...Object.entries(producerProducts).map(([id, group]) =>
    mapRows(group, 'product', parentCodes[id][0])));
  const unadjusted = Object.values(selected).filter(row => row.adjustment === 'NSA').length;
  if (!unadjusted || (review.unadjustedProductCount !== undefined && review.unadjustedProductCount !== unadjusted)) {
    throw new Error('Check Table 2 adjustment footnotes. Found ' + unadjusted + ' selected products marked (2).');
  }
  const revisions = [...monthly.entries()].slice(0, -1).reverse().map(([period, row]) => ({
    period, before: prior.get(period)?.rates ?? 'first_published', after: row.rates,
  }));
  const report = {
    schemaVersion: 1, kind: 'ppi', referencePeriod, publishedAt: effectiveAt, capturedAt, verifiedAt, sourceUrl,
    headline: rates.headline, annual, drivers, weightsAsOf,
    finalDemand: mapRows({ ...finalDemand, ...flatten(finalDetails), ...finalExclusions }, 'final'),
    inputs: mapRows({ ...intermediateDemand, ...flatten(inputDetails) }, 'inputs'),
    products: selected, previousRelease, revisions, ...(note ? { note } : {}),
  };
  const error = reportIssue(report, {
    catalyst: 'ppi', referencePeriod, effectiveAt, actual: event.values.firstActual.scaledInt, asOf: now,
  });
  if (error) throw new Error(error);
  const before = revisions[0].before;
  if (before === 'first_published' ? event.values.previousAsKnown !== null :
    before.headline !== event.values.previousAsKnown?.scaledInt) {
    throw new Error('Table A does not match the previously known PPI rate.');
  }
  return report;
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  for (const key of ['slug', 'review', 'current', 'previous']) {
    if (typeof flags.get(key) !== 'string') throw new Error('Missing --' + key);
  }
  const read = path => readFileSync(path, 'utf8');
  const catalog = JSON.parse(read(join(flags.get('data-dir') ?? MACRO_DATA_DIR, 'events.json')));
  const candidate = preparePpiReport({
    event: catalog.events.find(row => row.slug === flags.get('slug')),
    review: JSON.parse(read(flags.get('review'))),
    current: read(flags.get('current')), previous: read(flags.get('previous')),
  });
  process.stdout.write(JSON.stringify(candidate, null, 2) + '\n');
}
