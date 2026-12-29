// Offline conversion of saved English BoJ decisions and Bank's View PDFs
// extracted with pdftotext -layout. Never changes the catalog or original tape.
import { readFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { bojDocument, tokyoDate } from '../src/macro/boj.ts';
import { matchesBojEvent, validBojProjections } from '../src/macro/bojValidation.ts';
import { alignBojSession } from '../src/macro/bojWindow.ts';
import { reportIssue } from '../src/macro/reportValidation.ts';
import { MACRO_DATA_DIR, parseCliArgs } from './macro-io.mjs';

function check(value, message) {
  if (!value) throw new Error(message);
  return value;
}

const squash = s => s.replace(/\s+/g, ' ').trim();
const dayFormat = new Intl.DateTimeFormat('en-US', { dateStyle: 'long', timeZone: 'Asia/Tokyo' });

function pageWith(text, phrase) {
  const pages = text.split('\f');
  const index = pages.findIndex(page => squash(page).includes(phrase));
  check(index >= 0 && !pages.slice(index + 1).some(page => squash(page).includes(phrase)), 'Expected one page with ' + phrase);
  return { page: index + 1, body: pages[index] };
}

function localTime(date, time) {
  const instant = new Date(date + ' ' + time + ' GMT+0900');
  check(Number.isFinite(+instant) && dayFormat.format(instant) === date, 'Invalid JST date: ' + date);
  return instant.toISOString().replace('.000Z', 'Z');
}

function scheduled(body, label, meeting) {
  const line = squash(body).split(label + ' -- ')[1];
  const [, date, year, time] = check(/^[A-Za-z]+, ([A-Za-z]+ \d{1,2})(?:, (\d{4}))? at (\d{1,2}:\d\d)\b/.exec(line),
    'Check the release schedule for ' + label);
  return localTime(date + ', ' + (year ?? meeting.slice(0, 4)), time);
}

function tenths(value) {
  check(/^[+\-−]?\d+\.\d$/.test(value), 'Invalid Outlook value: ' + value);
  return Number(value.replace('−', '-').replace('.', ''));
}

export function readBojOutlook(text, publishedAt, metadata) {
  check(squash(text).startsWith(dayFormat.format(new Date(publishedAt)) + ' Bank of Japan'), 'Wrong Bank’s View date.');
  const { page: tablePage, body } = pageWith(text, 'Forecasts of the Majority of the Policy Board Members');
  const rows = body.split('Notes:')[0].split(/\r?\n/).map(squash).filter(Boolean);
  const horizons = {};
  // Use only the bands above a "Fiscal YYYY" label and the bracketed
  // medians below it. The intervening rows quote the preceding edition.
  for (const [i, row] of rows.entries()) {
    if (!row.startsWith('Fiscal ')) continue;
    const [, year, ...actuals] = row.split(' ');
    const bands = rows[i - 1].split(' ');
    const medians = rows[i + 1].split(' ');
    check(!Object.hasOwn(horizons, year) && [0, 2].includes(actuals.length) &&
      medians.length + actuals.length === 3 && bands.length === medians.length * 3, 'Incomplete or duplicate BoJ row: ' + row);
    const values = medians.map((cell, j) => {
      const [low, to, high] = bands.slice(j * 3, j * 3 + 3);
      check(to === 'to' && /^\[.+\]$/.test(cell), 'Check BoJ median and range.');
      return { low: tenths(low), median: tenths(cell.slice(1, -1)), high: tenths(high) };
    });
    const [gdp, cpi, exEnergy] = [...values, ...actuals.map(v => ({ actual: tenths(v) }))];
    horizons[year] = { gdp, cpi, exEnergy };
  }
  const { growthRisk, priceRisk, fullReport } = metadata;
  const result = { publishedAt, sourceUrl: bojDocument(tokyoDate(publishedAt), 'view'), tablePage, horizons,
    growthRisk, priceRisk, ...(fullReport && { fullReport }) };
  check(validBojProjections(result, fullReport?.publishedAt ?? publishedAt), 'Check BoJ fiscal years, medians, ranges and sources.');
  return result;
}

function basisPoints(value) {
  check(/^-?\d+\.\d{1,2}$/.test(value), 'Check BoJ rate: ' + value);
  return Math.round(Number(value) * 100);
}

function members(text) {
  if (!text) return [];
  return text.replace(/,? and /g, ', ').split(', ').map(name => {
    const [, family, given] = check(/^([A-Z]+) ([A-Z][a-z]+)$/.exec(name), 'Review BoJ member: ' + name);
    return family[0] + family.slice(1).toLowerCase() + ' ' + given;
  });
}

function guidelineVote(words, body, against, alternative, previous) {
  const roll = check(body.split('Policy Board members present:')[1], 'Missing BoJ attendance list.').split('[Others present]')[0];
  const present = [...roll.matchAll(/^\s*([A-Z]+ [A-Z][a-z]+)\b/gm)].flatMap(m => members(m[1]));
  const guideline = words.slice(0, words.indexOf('overnight call rate'));
  const [tally, yes, no] = check(/(\d+)-(\d+) majority vote|unanimous vote/.exec(guideline), 'Check the published BoJ tally.');
  if (tally === 'unanimous vote') {
    check(present.length === 9 && new Set(present).size === 9 && !against?.length && alternative === undefined,
      'Check attendance for unanimous BoJ vote.');
    return { tally, vote: { for: present, against: [], absent: [] } };
  }
  const [, voters, dissent, absent] = check(/Voting for the action: ([^.]+)\. Voting against the action: ([^.]+)\.(?: Absent: ([^.]+)\.)?/.exec(words),
    'Check the BoJ roll call.');
  const vote = { for: members(voters), against, absent: members(absent) };
  const names = members(dissent);
  const participants = [...vote.for, ...names];
  check(participants.length === present.length && new Set(present).size === present.length &&
    participants.every(name => present.includes(name)), 'BoJ votes and attendance differ.');
  check(vote.for.length === Number(yes) && names.length === Number(no) && names.length === against?.length &&
    names.every((name, i) => against[i].member === name && against[i].preferred === (alternative ?? previous.headline)) &&
    (alternative !== undefined || words.includes('to maintain the guideline')), 'Check BoJ votes and preferred rates.');
  return { tally, vote };
}

export function readBojDecision(text, previous, against) {
  const words = squash(text);
  const date = check(/^([A-Za-z]+ \d{1,2}, \d{4}) Bank of Japan /.exec(words), 'Missing BoJ decision date.')[1];
  const day = tokyoDate(localTime(date, '12:00'));
  const { page: releasePage, body } = pageWith(text, 'Release dates and times:');
  const title = words.includes('Change in the Guideline for Money Market Operations')
    ? 'Change in the Guideline for Money Market Operations' : 'Statement on Monetary Policy';
  const publishedAt = scheduled(body, title, day);
  check(tokyoDate(publishedAt) === day, 'BoJ cover and publication date differ.');
  const targets = [...words.matchAll(/overnight call rate to remain at around ([-\d.]+) percent/g)].map(m => basisPoints(m[1]));
  const [headline, alternative] = targets;
  check(targets.length && targets.length <= 2 && previous, 'Check the overnight target and preceding decision.');
  const { tally, vote } = guidelineVote(words, body, against, alternative, previous);
  let { deposit, lending, effectiveOn } = previous;
  if (title.startsWith('Change')) {
    deposit = basisPoints(/reserve balances\) will be ([-\d.]+) percent/.exec(words)?.[1]);
    lending = basisPoints(/under the complementary lending facility will be ([-\d.]+) percent/.exec(words)?.[1]);
    const dates = [...words.matchAll(/effective from ([A-Za-z]+ \d+, \d{4})\./g)];
    check(dates.length === 2 && dates[0][1] === dates[1][1] &&
      words.includes(tally + ', to change the interest rates applied to its measures'),
    'Check facility vote and effective dates.');
    effectiveOn = tokyoDate(localTime(dates[0][1], '00:00'));
  } else check(headline === previous.headline, 'Missing BoJ change notice.');
  return { publishedAt, sourceUrl: bojDocument(day, 'decision'), releasePage, headline, deposit, lending, effectiveOn, vote };
}

export function prepareBojReport({ event, review, decision, outlook, now = new Date().toISOString() }) {
  check(event?.catalyst === 'boj' && event.schedulingStatus === 'released' && event.values.firstActual &&
    event.values.previousAsKnown, 'Verify the BoJ target and preceding decision first.');
  const { capturedAt, verifiedAt, previous, against, takeaway, topics, operations, wording, conference, opinions, minutes } = review;
  const rates = readBojDecision(decision, previous, against);
  const { publishedAt } = rates;
  const day = tokyoDate(publishedAt);
  const { body } = pageWith(decision, 'Release dates and times:');
  check(!!outlook === !!review.projections && !!outlook === body.includes('Outlook Report'), 'Check Bank’s View and Outlook metadata.');
  if (outlook) {
    check(scheduled(body, "The Bank's View", day) === publishedAt && (!review.projections.fullReport ||
      scheduled(body, 'Full text', day) === review.projections.fullReport.publishedAt), 'Check Outlook release times.');
  }
  if (opinions) check(scheduled(body, 'Summary of Opinions', day) === opinions.publishedAt, 'Check Summary of Opinions date.');
  if (minutes) check(scheduled(body, 'Minutes of the Monetary Policy Meeting', day) === minutes.publishedAt, 'Check minutes date.');
  const report = {
    schemaVersion: 1, kind: 'boj', referencePeriod: event.referencePeriod, ...rates, capturedAt, verifiedAt, previous,
    takeaway, topics, operations, ...(wording && { wording }),
    ...(outlook && { projections: readBojOutlook(outlook, publishedAt, review.projections) }),
    ...(conference && { conference }), ...(opinions && { opinions }), ...(minutes && { minutes }),
  };
  const problem = reportIssue(report, { catalyst: 'boj', effectiveAt: event.effectiveAt, referencePeriod: event.referencePeriod,
    actual: event.values.firstActual.scaledInt, asOf: now });
  if (problem) throw new Error(problem);
  check(matchesBojEvent(report, event), 'Check BoJ rate, official publication minute, previous release and calendar.');
  return report;
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const { flags } = parseCliArgs(process.argv.slice(2));
  for (const key of ['slug', 'review', 'decision']) check(typeof flags.get(key) === 'string', 'Missing --' + key);
  const read = path => readFileSync(path, 'utf8');
  const catalog = JSON.parse(read(join(flags.get('data-dir') ?? MACRO_DATA_DIR, 'events.json')));
  const event = catalog.events.find(row => row.slug === flags.get('slug'));
  const report = prepareBojReport({ event, decision: read(flags.get('decision')), review: JSON.parse(read(flags.get('review'))),
    outlook: flags.has('outlook') ? read(flags.get('outlook')) : undefined });
  let candidate = report;
  if (flags.has('session')) {
    const session = JSON.parse(read(flags.get('session')));
    check(session.slug === event.slug, 'Wrong BoJ session.');
    candidate = check(alignBojSession(session, report.publishedAt, session.revision + 1), 'Incomplete BoJ session.');
  }
  process.stdout.write(JSON.stringify(candidate, null, 2) + '\n');
}
