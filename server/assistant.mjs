import { createHash, randomUUID } from 'node:crypto';
import { readFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { basename, dirname, join } from 'node:path';
import { performance } from 'node:perf_hooks';
import { createReports } from './reports.mjs';
import { MAX_BATCH, TYPED_OVER_FORMULA, TYPED_WHERE_FORMULA_FAILS, cellHolds, renamesWithSuffix, sameAsFormula, uniqueIdIndex } from './batch.mjs';
import { checkData, freshIssues, latestIssues } from './checks.mjs';
import { agreedFixes, markApplied } from './review.mjs';
import { CERTAINTIES, allSuggestions, suggestionPage } from './suggestions/index.mjs';
import { formulaGroup } from './suggestions/formulas.mjs';
import { freshAlerts } from './alerts.mjs';
import { msg, tpl, withoutMsgs } from './messages.mjs';
import { columnKeys, columnOf, comparable, isSumField, labelFor, moduleMap, simpleSum, validateValues, withColumnNames } from './schema.mjs';
import { TUBE_FIELD, isIdValue, isUnique } from './verifications.mjs';
import { listOptions, listProblem } from './verify.mjs';
import { findWalk, monitoringLib, queueWalk, refreshAndFindWalk, walkDraft, walkRows } from './walks.mjs';
import { bestReading, createWalkIds } from './walk-ids.mjs';
import { KINDS, isNone, kindByLabel, noteText, reviewColumns, show as showValue } from './notebook.mjs';
import { HIDDEN_COLUMNS, NOTEBOOK_COLUMNS, isNotWritten, notWrittenWhy } from './proposal-columns.mjs';
import { createFormulaReader, isFormulaError, sameResult } from './formula-gives.mjs';
import { FORMULA_ROWS, checkFormula, isFormulaValue, sameFormula, withRow } from './formula-write.mjs';
import { FILTERS_DOC, FIND_BUDGET, RECORD_TOOLS, TABLE_FROM, cachedRows, compactRecord, countRecords, findRecords, pickRows, rangesOf, recordsWithId, resolveRows, selectRecords, sheetStamp, tableOf } from './records-tool.mjs';
import { RESULT_BUDGET, fitList, fitResult } from './tool-budget.mjs';
import { MATCH_NOTEBOOK_TOOL, createNotebookMatcher, matchSummary, proposalPage, withLinesFile, writeLinesFile } from './notebook-tool.mjs';
import { duplicateIdRow, insectaryBaseRows, insectaryIdPlaces, insectaryIdRow, newRowFormulaFields, protectedFields, rowInsertLocked, suffixedId } from './premade.mjs';
import { formulaNotes, isPlaceholder, newRowFormulas, newRowPatternFields, sheetPatterns } from './formula-patterns.mjs';
import { shiftFormula } from './sheets.mjs';
import { parseFormula, relativeFormula } from './formula.mjs';
import { formulaCostAnswer, proposalFormulaCost } from './formula-cost.mjs';
import { claimHolder, claimsOf } from './claims.mjs';
import { BETWEEN_ROWS, PEEK_ROWS, VIEW_LEFT_OUT_NOTE, VIEW_PARAM, VIEW_UPDATE, readView, showBetween, viewColumns } from './proposal-view.mjs';
import { proposalSampleWarnings } from './preserved.mjs';
import { briefLookAt, issuesByRecord, lookAt, rowIssues } from './look-at.mjs';
import { compareWithSheet, currentRecord } from './needs-review.mjs';
import { carryChecks, dropDoubt, setChecked, uncheckedDoubts, unfilledUnreadable, withoutUnchecked } from './doubts.mjs';
import { decide, editedInSheet, forget, lastEdit, lastEditsOf, resolveSheetEdits, sheetChangesOf, shownValue, takenRow, takenRows } from './sheet-edits.mjs';
import { tellChat } from './t3tell.mjs';
import { KNOWLEDGE_TOOLS, createKnowledge, runKnowledgeTool } from './knowledge.mjs';
import { withInputNotes } from './tool-input.mjs';
import { HISTORY_TOOLS, HISTORY_TOOL_NAMES, runHistoryTool } from './history.mjs';
import { INVITE_TOOLS, INVITE_TOOL_NAMES, runInviteTool } from './invite-tool.mjs';
import { PHOTO_TOOLS, brief as readingBrief, createPhotoLinksTool } from './photo-links-tool.mjs';
import { photoFoldersOf } from './photo-links.mjs';
import { IMAGES, RENAME_TOOLS, RENAME_TOOL_NAMES, createRenamePhotos } from './rename-photos.mjs';
import { SITE_TOOLS, SITE_TOOL_NAMES, createSiteUpdates } from './site-updates.mjs';
import { RACK_TOOLS, RACK_TOOL_NAMES, createRackTools, saveReading } from './rack-tools.mjs';
import { NO_SCAN, SCAN_TOOLS, SCAN_TOOL_NAMES, findScan, isStale, putScanRacks, scanConflict, scanGet, scanRacks } from './scans.mjs';
import { tokenFrom as driveToken } from './drive.mjs';
import { DOC_TOOLS, DOC_TOOL_NAMES } from './doc-review.mjs';
import { MEETING_DOC_TOOLS, MEETING_DOC_TOOL_NAMES, createMeetingDocs, googleBackend as meetingGoogle, simBackend as meetingSim } from './meeting-doc.mjs';
import { RACK_FIELDS, RACK_ROW_FIELDS, changesProblems, depositIssues, newDeposit, rackInput, routeRowEdit, rowWell, scanIssue, turnWells, turnedWell, wellName } from './rack-deposit.mjs';
import { MAPS_TOOLS, MAPS_TOOL_NAMES, createMapsTools } from './maps-tools.mjs';
import { WEATHER_TOOLS, WEATHER_TOOL_NAMES, createWeatherTool } from './weather-tool.mjs';
import { WA_SEARCH_TOOLS, WA_SEARCH_TOOL_NAMES, createWhatsAppSearch } from './wa-search.mjs';
import { clutchPhotoDir as clutchPhotoFolder } from './clutch-photos.mjs';
import { DRIVE_PHOTO_TOOLS, DRIVE_PHOTO_TOOL_NAMES, createDrivePhotos } from './drive-photos.mjs';
import { GALLERY_TOOLS, GALLERY_TOOL_NAMES, createGallery } from './photo-gallery.mjs';
import { PHOTO_FACTS_TOOLS, PHOTO_FACTS_TOOL_NAMES } from './photo-facts.mjs';
import { CURATION_TOOLS, CURATION_TOOL_NAMES, createCuration, curationSummary, runPhotoFactsTool } from './photo-curation.mjs';
import { createIdentifier } from './identifier.mjs';
import { headSides, identifyUpload } from './identify-photos.mjs';
import { MODELS } from './offline-id.mjs';
import { createInvitations, mailerFromEnv } from './invitations.mjs';
import { QUERY_HINT, QUERY_TOOL, createQueryRunner, formatRows, isRecursive, sqlProblem, toolsNamed } from './query-tool.mjs';
import { withDateNote, withQueryNote } from './manifest-dates.mjs';
import { createSheetsCopy } from './replica.mjs';
import { createT3Chats } from './t3chats.mjs';
import { photoCacheDir } from './photos.mjs';
import { PHOTO_SIZES, attachmentFile, attachmentsDir, createPhotoCopies, photoPage, photosOf } from './proposal-photos.mjs';

const bad = (status, code, message) => ({ status, body: { error: { code, message } } });
const now = () => new Date().toISOString();
const clip = (value, length = 1200) => String(value ?? '').slice(0, length);
/** Codes of a save (server/batch.mjs, server/premade.mjs) refused before anything of it was written. */
const REFUSED_WHOLE = new Set([
  'BATCH_CONFLICT',
  'WRITE_REJECTED',
  'CELLS_PROTECTED',
  'ROWS_PROTECTED',
  'NO_ROWS_LEFT',
  'ID_LOCKED',
  'ID_SERIES',
  'NO_TEMPLATE',
  'INVALID_VALUES',
  'BATCH_TOO_LARGE',
  'REQUEST_ID_CONFLICT',
  'SHUTTING_DOWN',
]);
/** The identifiers that tell a new row apart, per sheet: two pending proposals writing the same one overlap. */
const OVERLAP_KEYS = {
  Insectary_stocks: ['CLUTCH NUMBER'],
  Insectary_data: ['Insectary_ID'],
  Collection_data: ['FieldMark_ID', 'Insectary_ID'],
};
const owner = user => String(user?.id ?? user?.username ?? '');
const json = value => JSON.stringify(value);
const EDITORS = ['editor', 'reviewer', 'admin'];
/**
 * Rows of one proposal at most (as one save takes at most, server/batch.mjs MAX_BATCH): its
 * table is reviewed and applied as a whole, and get_proposal lists them all. A `bulk` call
 * picks up to as many.
 */
const PROPOSAL_ROWS = 500;
/** propose_changes: identifiers changed on more rows than this come doubtful (guardIdChanges). */
const ID_CHANGE_ROWS = 3;
/** get_walk waits this long for a walk being read (as drive_photos does), looking every WALK_POLL_MS. */
const WALK_WAIT_MS = 90_000;
const WALK_POLL_MS = 3000;
/** update_proposal: this many rows or more given the same cells are answered as one `sameChange` entry. */
const SAME_CHANGE_ROWS = 3;
const tooManyRows = n => `At most ${PROPOSAL_ROWS} rows per proposal (here ${n}): put the rest in another proposal.`;
/** Rows a `bulk` call may pick before those already holding its values are left out. */
const BULK_PICKED = 4 * PROPOSAL_ROWS;
/** Rows one proposal may take: more when it only writes formulas (one column's formula down the sheet). */
const rowCap = changes =>
  changes.length && changes.every(c => !c.create && Object.keys(c.values).every(f => c.formulaCells?.includes(f))) ? FORMULA_ROWS : PROPOSAL_ROWS;
/** Work done before the server answers other requests (a long list is built in turns this long). */
const TURN_MS = 50;
const narrower = () =>
  `One proposal takes at most ${PROPOSAL_ROWS} rows: narrow the filters (count_records says how many match, e.g. per month), or make another proposal for the rest.`;
const isoDate = serial => new Date(Date.UTC(1899, 11, 30) + serial * 864e5).toISOString().slice(0, 10);
/** A day as the team reads it (dd/mm/yyyy), in texts shown in the app. */
const dayFirst = serial => isoDate(Math.floor(serial)).split('-').reverse().join('/');
const TIME_FIELD = /(^|_)time$/i;
/** A time cell as people read it: the sheet's fraction of a day (0.4270833…) becomes 10:15; text stays. */
export const clockOf = value => {
  const n = typeof value === 'number' ? value : /^0?\.\d+$/.test(String(value ?? '').trim()) ? Number(value) : NaN;
  if (!(n >= 0 && n < 1)) return value;
  const minutes = Math.round(n * 1440) % 1440;
  return `${String(Math.floor(minutes / 60)).padStart(2, '0')}:${String(minutes % 60).padStart(2, '0')}`;
};
/** "9:20" in a time column becomes the day fraction Sheets stores (the grids show it as 9:20). */
const withSheetTimes = values =>
  !values || typeof values !== 'object' || Array.isArray(values)
    ? values
    : Object.fromEntries(
        Object.entries(values).map(([key, value]) => {
          const m = TIME_FIELD.test(key) && typeof value === 'string' && /^\s*([01]?\d|2[0-3]):([0-5]\d)\s*$/.exec(value);
          return [key, m ? (Number(m[1]) * 60 + Number(m[2])) / 1440 : value];
        }),
      );
/** A formula note (formula-patterns.mjs formulaNotes) for the assistant, on row `row`. */
const formulaNoteText = (note, row) =>
  note.code === 'usual'
    ? `Not the column's usual formula: ${note.n} of ${note.rows}${note.kind ? ` ${note.kind}` : ''} rows of the last year hold ${note.usual} (as on row ${row}). The table shows both.`
    : "Looks up whole columns (A:A) on every row: a fixed range (Insectary_data!$A$2:$A$30000) is lighter, and columns read from the same row are found once (MATCH in one column, INDEX in the others).";
/** A formula note for the table (Spanish, with its descriptor). */
const formulaNoteMsg = note =>
  note.code === 'usual'
    ? msg('No es la fórmula de la columna: {n} de {rows} filas{kind} del último año tienen {usual}', {
        n: note.n,
        rows: note.rows,
        kind: note.kind ? ` ${note.kind}` : '',
        usual: note.usual,
      })
    : msg('Busca en columnas enteras (A:A) en cada fila: un rango fijo es más ligero, y las columnas leídas de la misma fila se encuentran una vez (MATCH en una columna, INDEX en las demás)');
const parse = value => {
  try {
    return JSON.parse(value);
  } catch {
    return null;
  }
};

/*
 * What the assistant's values mean in a proposal. Emptying a cell is never
 * implicit: null (or leaving the column out) is "no change there", and only
 * { clear: true } empties a cell. A note the assistant adds keeps the team's
 * "d/m/yy INI: " form after what the cell holds; { replace } rewrites it.
 */
const VALUES_DOC =
  'Column → value, also in newRows and bulk set: dates YYYY-MM-DD, times H:MM; null or leaving the column out = no change; {"clear": true} empties the cell (in a new row both leave it empty).';
const VALUES_RULES = [
  '- {"clear": true} only when the person wants a cell emptied.',
  '- Notes (NOTES, Notes_…): only the new text; it goes after the note as "d/m/yy INI: text". {"replace": "…"} rewrites it, only when asked.',
].join('\n');
/**
 * A value the assistant dropped (null in update_proposal), or a cell the person
 * set back to the sheet's value ("Valor de la hoja"): the cell goes back to no change.
 */
const DROP = Symbol('drop');
/** The person took the assistant's value again ("Valor de la IA"): the one kept with their mark. */
const AI_VALUE = Symbol('ai value');
const NOTE_FIELD = /^notes?(?:_|$)/i;
/** A note already in the team's form: "29/9/26 FCH:", "16/06/2023 AA:", "23Ago26 PAS". */
const NOTE_PREFIX = /^\s*(?:\d{1,2}\s*[/.-]\s*\d{1,2}\s*[/.-]\s*\d{2,4}|\d{1,2}\s*[A-Za-z]{3}\s*\d{2,4})\s+[A-ZÑ]{2,4}\b/;
const ECUADOR_DAY = new Intl.DateTimeFormat('en-CA', { timeZone: 'America/Guayaquil' });
const ecuadorDay = () => ECUADOR_DAY.format(new Date());
/** How to name a notebook photo (match_notebook, update_proposal, show_rows). */
const PHOTO_NOTE =
  'Give `photo` as the attachment\'s file name (or {name, note}): from "[Attached image … saved at …]", or an older chat\'s in the T3 attachments folder (its name starts with that chat\'s id)';
/** Rows a table shown with show_rows holds at most, and the columns it shows when the assistant names none. */
const TABLE_ROWS = 500;
const TABLE_COLUMNS = 20;
/** A sheet's ID columns when the app names none for it (Sperm_dissections: Father_CAMid, Mother_CAMid). */
const ID_LIKE = /(?:^|_)ID$|CAM_?id$/i;

const TOOLS = [
  {
    type: 'function',
    function: {
      name: 'search_text',
      description:
        "Rows of any sheet whose ID or any cell contains a text (case ignored), the most recently changed first: 5 (`limit` up to 12, `offset`), each with its sheet, row, recordId and non-empty values, and `total`. A text that is a row's own ID gives only the rows with that ID; `everywhere: true`, every cell. For when you do not know the sheet or column. Rows of one sheet by identifiers or column conditions: `find_records`; counts: `count_records` or `query`.",
      parameters: {
        type: 'object',
        properties: { query: { type: 'string', description: 'The text, e.g. a CAM, a tube, a name in the notes' }, module: { type: 'string', description: 'Only this sheet' }, everywhere: { type: 'boolean' }, limit: { type: 'integer' }, offset: { type: 'integer' } },
        required: ['query'],
      },
    },
  },
  ...RECORD_TOOLS,
  QUERY_TOOL,
  {
    type: 'function',
    function: {
      name: 'get_record',
      description:
        'One row: its sheet and row, every non-empty value (formula cells computed), `formulaColumns` and the sums kept as formulas (=16+2-1); `formulas: true`: the text of every formula cell.',
      parameters: {
        type: 'object',
        properties: {
          id: { type: 'string', description: 'recordId, or the ID in the sheet (W2B, CAM079891, a clutch)' },
          sheet: { type: 'string' },
          formulas: { type: 'boolean' },
        },
        required: ['id'],
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'describe_sheet',
      description:
        "A sheet's columns: type, `formula: true`, `protected`/`notWritten` (left to the sheet), and for dropdown columns `allowed`: the sheet's list (from Lists; strict = other values refused), long ID lists (CAM pools, tubes) as ranges of consecutive IDs, newest first. Other columns with few values give the values in use; free text a few `examples` and the `distinct` count.",
      parameters: {
        type: 'object',
        properties: {
          module: { type: 'string', description: 'The sheet, e.g. Insectary_data' },
          columns: { type: 'array', items: { type: 'string' }, description: 'Only these columns' },
          latestRows: { type: 'integer', description: 'Also the latest n filled rows (up to 10)' },
        },
        required: ['module'],
      },
    },
  },
  ...KNOWLEDGE_TOOLS,
  {
    type: 'function',
    function: {
      name: 'run_report',
      description: [
        'A fixed summary table over the rows in use, with `method` (what it counts and what it does not mean) and the first rows it read as sources to cite. Any other count or grouping: `count_records` or `query`.',
        '- overview: rows with data per sheet, every sheet.',
        '- counts: rows of `module` (required) per value of `field` (default SPECIES), empty ones as "(missing)".',
        '- stages: Insectary_stocks, the totals of NUMBER OF EGGS / LARVAE / PUPA / ADULTS and how many clutches have each.',
        '- crosses: Melinaea_crosses, attempts with and without Mating_started, and with an egg count.',
        '- samples: Pheromones_data, rows without CAM_ID, without a tube, without Treatment.',
        '- quality: `field` (default CAM_ID) of `module` (default Collection_data): rows, rows without it, values repeated.',
        '- daily / weekly: rows per day of the last 14 days (default Collection_data) / per week, from Monday, of the last 16 (default Insectary_data), by their first date column.',
      ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          kind: { type: 'string', enum: ['overview', 'counts', 'stages', 'crosses', 'samples', 'quality', 'daily', 'weekly'] },
          module: { type: 'string', description: 'The sheet' },
          field: { type: 'string', description: 'The column (counts, quality)' },
        },
        required: ['kind'],
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'review_issues',
      description:
        [
          "The Revisión tab's «Problemas» and «Alertas» (read-only): the inconsistencies the app's checks find in the workbook, the fixes people agreed on there, and the alerts. Its «Sugerencias»: `review_suggestions`.",
          '- Without `kind`: how many issues there are of each kind and sheet, how many agreed fixes wait (`agreed`) and how many alerts there are. Then ask for one kind or sheet, paging with `offset`.',
          '- From 6 issues on they come as lists in the order of `columns` (`more`: an object with the rarer fields), what all of them share in `same`. An issue without `id` has the id `kind:recordId:field`.',
          "- Each issue: kind, sheet, row, recordId, label, field, value, problem (Spanish), related (the other rows involved), and `fix` = {recordId, values} when the checks compute the right value (`review_suggestions` source `check_fixes` gives each fix its certainty). Without a fix, the rows disagree and the data alone do not say which is right.",
          '- Photo issues add cam, strength (fuerte/media/baja/dudosa: how often such a reading was right), curation (an earlier decision), photos, envelopeText (what was read on the envelope in the photo), envelopeCamid, prediction. An issue with `task.text` is work on the photos in Drive, not a sheet change.',
          '- show "agreed": the corrections people agreed on (accepted, or another value given). fixes: {issueId, recordId, sheet, row, label, values, note, decidedBy}, made with one `propose_changes` (values merged per recordId, notes kept) given their issueIds, so Revisión marks them applied; tasks: Drive work on the photos; needsValue: accepted without a value; stale: the row changed since the verdict.',
          '- show "alerts": camPools (per range of each CAM pool in Lists: size, used, highest, next free, left above the highest, gaps, last use; under 50 or 15 % left is an alert, PAS or AA hand out new ranges; level next: the next range is already on Lists; idle: last used over ~6 months ago, information only), preserveRule (Ithomiini species with 30 or more Collected_Preserved from Ikiam, Casa de Lin or Mariposario Ikiam, the day each reached 30, those preserved after; close = 25–29; by default how many reached it and those lately, all with `full: true`), missingSamples (insectary butterflies preserved without CAM_ID or Tube_1_id, or Killed_Preserved with NA in them; those of the last 180 days are alerts), openCensuses (censuses open in the Censo tab with no marks for more than 7 days: species, day, expected, who opened it; covered: disappearances of its species dated within 7 days of its day, entered another way, so the census was done), censusProposals (proposals with census disappearances pending more than 14 days, by chat: title, who, proposals, disappearances (each butterfly once), open (of those, still without a death date), rows/changed (rows changed since drafted), stale (do not apply: redo from the notebook), since), and `alerts`: the texts the app shows.',
        ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          show: { type: 'string', enum: ['issues', 'agreed', 'alerts'], description: 'Default issues' },
          sheet: { type: 'string', description: 'Only this sheet, e.g. Collection_data' },
          kind: {
            type: 'string',
            description:
              'Comma-separated: repeat (a unique ID or a tube in two rows), id_format (an ID with a digit more or less than its series, e.g. FS + 7 digits among FS + 8), cam_cross (one CAM on two butterflies across Collection_data and Insectary_data / Wing_tissue), list (outside a strict list), insectary_link (Collected_Sent2Insectary without its Insectary_data row, or the reverse), link_mismatch (the two rows of one butterfly disagree), date_order, future_date, bad_date (no date in a date column), missing_sample (preserved without CAM_ID or Tube_1_id), preserved_na (Death_cause Killed_Preserved but CAM_ID NA and no tube: the cause and the preservation cells disagree), mark_reuse (a FieldMark_ID on two species), walk_doubt (a Wikiloc point stored without a row, its pairing doubtful: row = the likeliest or null, related = the candidates; a person pairs it in Monitoreo → Dudas), photo_camid (envelope CAM ≠ photo file name: Drive task), photo_extra (another butterfly\'s photos in a CAM folder: Drive task), envelope_sex, envelope_species (ocr = {read, sheet}; group = the batch), photo_missing (preserved over 30 days, no photos), ai_species (the Wings Gallery model sees another species; a person decides)',
          },
          recordId: { type: 'string', description: 'Only the issues of this row' },
          limit: { type: 'integer', description: '1 to 200, default 20 (agreed: 1 to 100, default 100)' },
          full: { type: 'boolean', description: 'alerts: the whole preserveRule' },
          offset: { type: 'integer' },
        },
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'find_walk',
      description:
        'Search indexed Wikiloc walks across configured team profiles (e.g. 13756119, 11910200) in SQLite. Pass refresh:true when a walk from today or recent days is missing from the index: it checks the user\'s (or profile_id\'s) Wikiloc profile live through the server\'s importer (~15–60 s) before searching. Never fetch wikiloc.com directly. Pass a returned trail_url to queue_walk → get_walk when full waypoints/photos are needed.',
      parameters: {
        type: 'object',
        properties: {
          date_from: { type: 'string', description: 'Start recorded date, YYYY-MM-DD' },
          date_to: { type: 'string', description: 'End recorded date, YYYY-MM-DD' },
          month: { type: 'string', description: 'Recorded month, YYYY-MM (e.g. 2022-12)' },
          place: { type: 'string', description: 'Place or title keywords (case and accents ignored)' },
          profile_id: { type: 'string', description: 'Wikiloc numeric profile ID (e.g. 11910200 or 13756119), or "all" with refresh:true' },
          limit: { type: 'integer', description: 'Max walks to return (1–100, default 20)' },
          refresh: { type: 'boolean', description: 'Check Wikiloc live via the server importer before searching (editors only; checks the signed-in person\'s profiles unless profile_id is given)' },
        },
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'queue_walk',
      description:
        "Queue a Wikiloc monitoring walk (trail URL) for the app server's Wikiloc importer, which reads the public trail page, usually within a minute or two. A walk already read returns its walkId at once. Then `get_walk` gives its points and rows.",
      parameters: {
        type: 'object',
        properties: {
          url: { type: 'string', description: 'Wikiloc trail link, e.g. https://es.wikiloc.com/rutas-senderismo/…-123456789' },
          refresh: { type: 'boolean', description: 'Read it again even if already read (notes corrected in Wikiloc)' },
        },
        required: ['url'],
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'get_walk',
      description:
        [
          'A Wikiloc walk read from its public page (no GPS times). While it is being read the answer waits for it, a minute and a half at most; then its queue status.',
          '- points: each with its parsed note (species, subspecies, sex, time, height, weather, mark; transect section from the GPS position), inSheet (already in Collection_data) and the Monitoreo checks (recapture, mark on another species, 30-preserved rule, missing parts).',
          "- newRows: the points not in the sheet as Collection_data rows in the app's import template, for ONE `propose_changes`. Preserved points come without CAM_ID and Tube_1_id: ask for them (envelope, tube label) or leave them out and say so.",
          '- problems: the day or collector is unknown: ask, then pass `date` / `collector`.',
          "- walk.proposalId: the walk's table made in Monitoreo → Importar (with each point's photo and the photo identifier's species); when it is pending, change it with `update_proposal` instead of proposing the rows again.",
          'Once applied, the person puts the walk on the map in Monitoreo → Importar («Pasar al mapa … ya registrados en la hoja»).',
        ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          url: { type: 'string' },
          walkId: { type: 'string' },
          date: { type: 'string', description: 'YYYY-MM-DD, when the title has no day' },
          collector: { type: 'string', description: 'As in Collection_data, e.g. "FCH - Franz Chandi"' },
        },
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'propose_changes',
      description:
        [
          'Draft edits to rows (`changes`) and/or new rows (`newRows`) as a table; nothing is written until the person confirms.',
          '- One proposal per task (a walk, a kind of fix), a short note per row on where its values come from.',
          '- A row: `recordId`, or `sheet` + `id` (W2B, CAM079891, a clutch number).',
          '- A value typed in a formula cell is left to the formula when it gives the same, else written over it, doubtful; Insectary_ID takes only a suffix (W2B → W2B.1).',
          `- {"formula": "=..."}: English names, commas, {row} = the row's number. Down a column: bulk \`rows\`, up to ${FORMULA_ROWS} rows if only formulas.`,
          "- A new Insectary_data row names its Insectary_ID and fills that ID's pre-made row; a second butterfly of a used ID takes a suffix (W2B.2), in a row inserted below (by PAS where the sheet refuses the app: the error says).",
          `- Up to ${PROPOSAL_ROWS} rows; \`bulk\`: the same values to many rows. \`photo\`, \`rotate\`: as in match_notebook.`,
          '- lookAt (returned): rows worth a look; tell the person what matters before they apply.',
          VALUES_RULES,
        ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          changes: {
            type: 'array',
            items: {
              type: 'object',
              properties: {
                recordId: { type: 'string' },
                sheet: { type: 'string' },
                id: { type: 'string' },
                values: { type: 'object', description: VALUES_DOC },
                note: { type: 'string' },
                highlight: { type: 'boolean' },
              },
              required: ['values'],
            },
          },
          newRows: {
            type: 'array',
            items: {
              type: 'object',
              properties: { sheet: { type: 'string' }, values: { type: 'object' }, note: { type: 'string' }, highlight: { type: 'boolean' } },
              required: ['sheet', 'values'],
            },
          },
          bulk: {
            type: 'array',
            description:
              'One sheet: `filters` (find_records), `recordIds` or `rows`; nonempty `set`: {"sheet":"Insectary_data","filters":{"Sex":{"empty":true}},"set":{"Sex":"NOT_COLLECTED"}}. Skips unchanged.',
            items: {
              type: 'object',
              properties: {
                sheet: { type: 'string' },
                filters: { type: 'object' },
                recordIds: { type: 'array', items: { type: 'string' } },
                rows: { type: 'object', description: '{from, to}: sheet row numbers, pre-made rows too' },
                onlyWhereFormula: { type: 'boolean' },
                replacesFormula: { type: 'string', description: 'Only cells holding this formula ({row})' },
                set: { type: 'object' },
                note: { type: 'string' },
              },
              required: ['sheet', 'set'],
            },
          },
          missingFormulas: {
            type: 'array',
            description:
              "review_suggestions «Fórmulas que faltan» groups (sheet · column · kind) to fill with the column's formula: certain and likely, or `certainty`.",
            items: {
              type: 'object',
              properties: { sheet: { type: 'string' }, column: { type: 'string' }, kind: { type: 'string' }, certainty: { type: 'string' } },
              required: ['sheet', 'column'],
            },
          },
          reason: { type: 'string' },
          issueIds: {
            type: 'array',
            items: { type: 'string' },
            description: 'review_issues it fixes (marked applied with it)',
          },
          photo: { description: 'As in match_notebook' },
          rotate: { description: 'As in match_notebook' },
          view: VIEW_PARAM,
        },
        required: ['reason'],
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'review_suggestions',
      description:
        [
          "The Revisión tab's «Sugerencias» (read-only): corrections the app computes from the workbook, each with its evidence and certainty. Its «Problemas» and «Alertas»: `review_issues`.",
          '- The first page also lists the sources with their description and counts.\n- From 6 suggestions on they come as lists in the order of `columns`, what all of them share in `same`.',
          '- Each suggestion: sheet, row, recordId, label, field, current, suggested (null = a person must decide), certainty, reason (the evidence, Spanish).',
          '- certainty: certain = only the spelling changes; likely = strong evidence; check = a lead for someone who knows.',
          '- manual: true = fixed by hand in Google Sheets (`propose_changes` cannot write it).',
          '- formula: true = `suggested` is a formula, written as {"formula": …}; a whole group at once: `propose_changes` missingFormulas.',
          "To make some of them: one `propose_changes` with those (the reason as each row's note). `check` suggestions and those without a value are for the person to decide first.",
        ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          source: { type: 'string', description: 'Only these sources (comma-separated), e.g. tubes,dates' },
          certainty: { type: 'string', description: 'certain, likely, check (comma-separated)' },
          sheet: { type: 'string', description: 'Only this sheet' },
          recordId: { type: 'string', description: 'Only the suggestions for this row' },
          q: { type: 'string', description: 'Text in the row label, the values or the reason' },
          limit: { type: 'integer', description: '1 to 200, default 20' },
          offset: { type: 'integer' },
        },
      },
    },
  },
  MATCH_NOTEBOOK_TOOL,
  // Historial: find a save, link to it, preview and undo (server/history.mjs).
  ...HISTORY_TOOLS,
  // Administrators invite people from a chat (server/invite-tool.mjs).
  ...INVITE_TOOLS,
  // Photo_links brought up to date with the photo folders on Drive, and those folders put in order (server/photo-links-tool.mjs).
  ...PHOTO_TOOLS,
  // The batch of wing photos open in the person's «Fotos» tab, before it is renamed (server/rename-photos.mjs).
  ...RENAME_TOOLS,
  // Photos uploaded to Drive without being renamed, read on the server (server/drive-photos.mjs).
  ...DRIVE_PHOTO_TOOLS,
  // Butterflies' photos shown beside the chat by their CAM IDs (server/photo-gallery.mjs).
  ...GALLERY_TOOLS,
  // What the archive's photos (envelope, gallery, wings) say beside the workbook (server/photo-facts.mjs).
  ...PHOTO_FACTS_TOOLS,
  // Those disagreements on a card for the person to accept or reject, one section at a time (server/photo-curation.mjs).
  ...CURATION_TOOLS,
  // The public sites (the Wings Gallery, the maps) brought up to date with the workbook (server/site-updates.mjs).
  ...SITE_TOOLS,
  // Read-only: tube racks read from photos of their bottoms, the LBI deposit sheet, tubes looked up (server/rack-tools.mjs).
  ...RACK_TOOLS,
  // Scans saved in the Escáner tab: read, and their racks put into the chat's deposit (server/scans.mjs).
  ...SCAN_TOOLS,
  // The weekly meeting's minutes document proposed with its agenda, made when a person applies it (server/meeting-doc.mjs).
  ...MEETING_DOC_TOOLS,
  // Comments on the instructions (#/instrucciones) and the changes proposed for them (server/doc-review.mjs).
  ...DOC_TOOLS,
  // Read-only: the maps' occurrence records and host plants, and the Wings Gallery's specimens with links and thumbnails (server/maps-tools.mjs).
  ...MAPS_TOOLS,
  // Read-only: the weather forecast for a collecting site, from Open-Meteo (server/weather-tool.mjs).
  ...WEATHER_TOOLS,
  // Read-only, team accounts only: the team's two WhatsApp groups, their whole history (server/wa-search.mjs).
  ...WA_SEARCH_TOOLS,
  {
    type: 'function',
    function: {
      name: 'show_rows',
      description:
        [
          "Show rows of one sheet as a read-only table; for an answer about many rows, keep the text to what they mean.",
          `- Rows: \`recordIds\` (or IDs), \`filters\` or \`field\` + \`values\` as in find_records; up to ${TABLE_ROWS}. \`columns\`: in order (default: IDs, then filled).`,
          "- `notes` on a row or cell (`field`), `highlight` marks it; `photo`, `rotate` as in match_notebook, a note's `photo` (0 = first) and `line` place its row.",
          '- `tableId`: change a shown table in place (what you leave out stays).',
        ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          title: { type: 'string' },
          sheet: { type: 'string' },
          recordIds: { type: 'array', items: { type: 'string' } },
          field: { type: 'string' },
          values: { type: 'array', items: { type: 'string' } },
          filters: { type: 'object' },
          columns: { type: 'array', items: { type: 'string' } },
          notes: {
            type: 'array',
            items: {
              type: 'object',
              properties: {
                recordId: { type: 'string' },
                field: { type: 'string' },
                text: { type: 'string' },
                highlight: { type: 'boolean' },
                photo: { type: 'integer' },
                line: { type: 'integer' },
              },
              required: ['recordId'],
            },
          },
          photo: { type: 'array' },
          rotate: { type: 'array', items: { type: 'integer' } },
          tableId: { type: 'string' },
        },
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'list_proposals',
      description:
        [
          "This chat's proposals and tables (show_rows), newest first (open, then last closed; `chatLink` opens them together).",
          "Fields: status, reason, rows, sheets, chat, createdAt, updatedAt, lastChangedBy, personEdits, doubtfulUnchecked, appliedAt/By, closedAt/By, `link` (6+: compact table `columns`/`same`).",
          "allChats or any filter: all your chats (default status: open). team: everyone's, with `by`, read-only.",
        ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          allChats: { type: 'boolean' },
          status: { type: 'string', description: 'Comma-separated (pending, needs_review, applied, discarded, shown, closed…) or any' },
          sheet: { type: 'string' },
          id: { type: 'string', description: "A row's ID in the sheet (W2B, a clutch) among its rows" },
          photo: { type: 'string', description: 'Part of a notebook photo file name' },
          since: { type: 'string', description: 'Created or changed since this date' },
          chat: { type: 'string', description: 'A T3 chat id (or its start)' },
          team: { type: 'boolean' },
          limit: { type: 'integer', description: '1 to 100, default 30' },
        },
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'apply_proposal',
      description:
        [
          "Write a pending proposal to Google Sheets, only when the person's latest message explicitly approves it ('sí, aplícalo', 'está correcto').",
          "- It writes what the table shows: your values and the person's, not cells set back to the sheet's value. `indexes`: only those rows; `sheet`: only that sheet's rows (the rest stays pending).",
          '- Unchecked doubtful cells (amber): nothing is written and the answer lists them: ask the person about each. Then `confirmDoubtful` writes them as they are (only when the person said so after seeing them), or `skipDoubtful` only the sure cells.',
          '- Unreadable cells still empty are never written (the sheet keeps its value); the answer lists them: ask the person for those values.',
        ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          proposalId: { type: 'string' },
          indexes: { type: 'array', items: { type: 'integer' } },
          sheet: { type: 'string' },
          confirmDoubtful: { type: 'boolean' },
          skipDoubtful: { type: 'boolean' },
        },
        required: ['proposalId'],
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'update_proposal',
      description:
        [
          'Revise a pending proposal (or a show_rows table) in place as the person corrects it.',
          '- rows: by `index` or `id`. A value replaces yours; null drops your change to that cell (never empties it); {"clear": true} empties it. `checked`: doubtful cells the person confirmed. `highlight`: false unmarks.',
          '- changes / newRows: more rows, as in propose_changes. removeRows: indexes or IDs. If a value fails its checks, nothing is saved.',
          '- Cells the person edited are theirs: kept, returned as conflicts; `overridePersonEdits` only when they ask.',
          '- `discard: true` alone: out of review (a table: closed); nothing is written. One applied one sheet at a time keeps the written rows.',
          'On a proposal no longer pending: what became of it (applied or discarded, when, by whom) and where further changes go.',
          'Returns `changed` (per row the cells set, `lookAt`), `removed`, the row count; `full: true`: every row.',
        ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          proposalId: { type: 'string' },
          photo: { description: 'As in match_notebook' },
          rotate: { description: 'As in match_notebook' },
          rows: {
            type: 'array',
            items: {
              type: 'object',
              properties: {
                index: { type: 'integer' },
                id: { type: 'string' },
                values: { type: 'object' },
                note: { type: 'string' },
                highlight: { type: 'boolean' },
                checked: { type: 'array', items: { type: 'string' } },
              },
            },
          },
          changes: { type: 'array', items: { type: 'object' } },
          newRows: { type: 'array', items: { type: 'object' } },
          removeRows: { type: 'array', items: { anyOf: [{ type: 'integer' }, { type: 'string' }] } },
          reason: { type: 'string', description: 'A new title, only if the subject changed' },
          overridePersonEdits: { type: 'boolean' },
          view: VIEW_UPDATE,
          full: { type: 'boolean' },
          discard: { type: 'boolean' },
        },
        required: ['proposalId'],
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'get_proposal',
      description:
        [
          "A proposal as the person sees it now: status (applied or closed: when, by whom), revision, photos, row `labels` by index, `lookAt` and `attention`:",
          "- personEdits: cells the person corrected or set back to the sheet's value (not written), with what you proposed;",
          '- doubtful: unchecked doubtful cells (value, alternatives, reason); unreadable: cells still empty (never written empty);',
          "- sheetChanged: cells edited in the sheet since you read them (by, at, `asProposed`, `cells`: read, now, proposed). Applying keeps the sheet's value unless the person chose yours; re-check, then update_proposal: your value goes over the sheet's, null keeps it. `inSheet`: the same in one line. rowTaken: a new row's pre-made row is in use now.",
          "`orderDiffers`: a notebook page's lines in another order in the sheet. `full: true`: every row (index, values, note, marks; `offset` continues a long one). A Photo_links reading: counts and examples.",
          'Read it when the person says they changed the table, before update_proposal on a proposal you did not just make, and before apply_proposal if they edited it. A teammate\'s: the same, with `by`, readOnly.',
        ].join('\n'),
      parameters: {
        type: 'object',
        properties: {
          proposalId: { type: 'string' },
          full: { type: 'boolean' },
          offset: { type: 'integer' },
          saveLines: { type: 'string', description: 'A page proposal to work/….json in paper order, as linesFile' },
        },
        required: ['proposalId'],
      },
    },
  },
];

/**
 * The tools most chats use (reading rows, the documents, a proposal from drafting to applying,
 * a notebook page): Claude Code loads them with the chat instead of behind its tool search, a
 * round trip saved on each one's first use.
 */
const ALWAYS_LOADED = new Set([
  'find_records',
  'query',
  'get_record',
  'describe_sheet',
  'propose_changes',
  'update_proposal',
  'get_proposal',
  'apply_proposal',
  'list_proposals',
  'match_notebook',
  'show_rows',
  // Small tools chats called before loading them, guessing their keys (retro 16 Nov 2026: 57 failed calls in its week).
  'row_history',
  'show_photos',
  'tubes_lookup',
  'send_sheet_photos',
  // A scan's ID pasted in the message (Escáner).
  'scan_get',
]);

/** Each tool's input schema by its name (server/tool-input.mjs checks the calls against it). */
const TOOL_SCHEMAS = new Map(TOOLS.map(t => [t.function.name, t.function.parameters]));

/** The tools as MCP's tools/list gives them to T3 Code's chats (and the app's AI instructions page shows them). */
export const mcpTools = () =>
  TOOLS.map(t => ({
    name: t.function.name,
    description: t.function.description,
    inputSchema: t.function.parameters,
    ...(ALWAYS_LOADED.has(t.function.name) ? { _meta: { 'anthropic/alwaysLoad': true } } : {}),
  }));

/** MCP's `initialize` answer. It has no `instructions`: they would go into every chat's fixed context (assistant/context-budget.json). */
export const mcpInitialize = protocolVersion => ({
  protocolVersion: protocolVersion ?? '2025-06-18',
  capabilities: { tools: { listChanged: false } },
  serverInfo: { name: 'ithomiini', version: '1.0.0' },
});

function init(db) {
  // New tables are made in one transaction (one write to disk, not one per column: server/store.mjs).
  const fresh = !db.isTransaction && !db.prepare("SELECT 1 FROM sqlite_master WHERE name = 'ai_proposals'").get();
  if (fresh) db.exec('BEGIN IMMEDIATE');
  try {
    initTables(db);
    if (fresh) db.exec('COMMIT');
  } catch (e) {
    if (fresh) db.exec('ROLLBACK');
    throw e;
  }
}
function initTables(db) {
  db.exec(`CREATE TABLE IF NOT EXISTS ai_threads (
    id TEXT PRIMARY KEY, owner_id TEXT NOT NULL, title TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL
  );
  CREATE INDEX IF NOT EXISTS ai_threads_owner ON ai_threads(owner_id, updated_at);
  CREATE TABLE IF NOT EXISTS ai_messages (
    id TEXT PRIMARY KEY, thread_id TEXT NOT NULL REFERENCES ai_threads(id) ON DELETE CASCADE,
    role TEXT NOT NULL, content TEXT NOT NULL, sources_json TEXT NOT NULL DEFAULT '[]',
    results_json TEXT NOT NULL DEFAULT '[]', proposals_json TEXT NOT NULL DEFAULT '[]', created_at TEXT NOT NULL
  );
  CREATE INDEX IF NOT EXISTS ai_messages_thread ON ai_messages(thread_id, created_at);
  CREATE TABLE IF NOT EXISTS ai_proposals (
    id TEXT PRIMARY KEY, thread_id TEXT NOT NULL REFERENCES ai_threads(id) ON DELETE CASCADE,
    owner_id TEXT NOT NULL, changes_json TEXT NOT NULL, reason TEXT, status TEXT NOT NULL,
    created_at TEXT NOT NULL, applied_at TEXT
  );`);
  const has = (table, column) =>
    db
      .prepare(`PRAGMA table_info(${table})`)
      .all()
      .some(c => c.name === column);
  if (!has('ai_messages', 'attachments_json'))
    db.exec("ALTER TABLE ai_messages ADD COLUMN attachments_json TEXT NOT NULL DEFAULT '[]'");
  if (!has('ai_proposals', 'applied_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN applied_json TEXT');
  // New rows of a proposal, once written: their record IDs (to show their sheet rows).
  if (!has('ai_proposals', 'created_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN created_json TEXT');
  // Issues of the Revisión tab a proposal fixes (review_issues show "agreed"): marked applied when it is written.
  if (!has('ai_proposals', 'issues_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN issues_json TEXT');
  // Proposals are revised in place (update_proposal, the person's edits in the table): a revision per
  // proposal, when and by whom ('ai' or 'person') it last changed.
  if (!has('ai_proposals', 'revision')) db.exec('ALTER TABLE ai_proposals ADD COLUMN revision INTEGER NOT NULL DEFAULT 1');
  if (!has('ai_proposals', 'updated_at')) db.exec('ALTER TABLE ai_proposals ADD COLUMN updated_at TEXT');
  if (!has('ai_proposals', 'last_by')) db.exec('ALTER TABLE ai_proposals ADD COLUMN last_by TEXT');
  // The T3 Code chat a proposal comes from (server/t3chats.mjs): its thread id ('' = looked for, not
  // found), its title then, and the tool-use id of the call that drafted it (to find the chat later).
  if (!has('ai_proposals', 't3_thread')) db.exec('ALTER TABLE ai_proposals ADD COLUMN t3_thread TEXT');
  if (!has('ai_proposals', 't3_title')) db.exec('ALTER TABLE ai_proposals ADD COLUMN t3_title TEXT');
  if (!has('ai_proposals', 't3_tool_use')) db.exec('ALTER TABLE ai_proposals ADD COLUMN t3_tool_use TEXT');
  // A notebook page's proposal (match_notebook): the page's lines, its notebook and its photos, so its
  // table shows every line in the notebook's order beside the photo.
  if (!has('ai_proposals', 'page_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN page_json TEXT');
  // A table of sheet rows the assistant shows the person (show_rows): its sheet, rows, columns and
  // notes. It is listed with the proposals but never written: status 'shown', then 'closed'.
  if (!has('ai_proposals', 'table_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN table_json TEXT');
  // A reading of the photo folders for Photo_links (sync_photo_links): its card (server/photo-links-tool.mjs).
  if (!has('ai_proposals', 'sync_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN sync_json TEXT');
  // One being written when the app stopped: what was written stays, the rest needs the folders read again.
  db.exec(
    "UPDATE ai_proposals SET status = 'pending', sync_json = json_set(sync_json, '$.stale', json('true')) WHERE sync_json IS NOT NULL AND status = 'applying'",
  );
  // How the assistant asked its proposal's table to be shown (the `view` of propose_changes): the
  // columns first or only, and the sheet's rows between its rows or not.
  if (!has('ai_proposals', 'view_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN view_json TEXT');
  // A proposal in needs_review compared with the sheet after a sync (server/needs-review.mjs).
  if (!has('ai_proposals', 'check_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN check_json TEXT');
  // Why its last apply failed ({ code, message, messageMsg, at, items }): told with its status until it is applied.
  if (!has('ai_proposals', 'last_error_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN last_error_json TEXT');
  // Each «Aplicar» of it ([{ n, at, by, sheets, rows, status }]): a proposal applied one sheet at a time
  // (its Insectary_data rows, then its Collection_data rows) stays pending until the last; its rows written
  // carry the apply's `n` (`applied`).
  if (!has('ai_proposals', 'applies_json')) db.exec('ALTER TABLE ai_proposals ADD COLUMN applies_json TEXT');
  db.exec('CREATE INDEX IF NOT EXISTS ai_proposals_owner_status ON ai_proposals(owner_id, status, created_at)');
  // The pending proposals of the whole team and their revisions, read without their rows (overlaps).
  db.exec('CREATE INDEX IF NOT EXISTS ai_proposals_status_revision ON ai_proposals(status, id, revision, updated_at)');
  // Personal tokens for agents outside the app (T3 Code projects) to use the same tools.
  db.exec(`CREATE TABLE IF NOT EXISTS ai_tokens (
    token_hash TEXT PRIMARY KEY, user_id TEXT NOT NULL, label TEXT NOT NULL, created_at TEXT NOT NULL, revoked_at TEXT
  )`);
  // A restarted process cannot know whether an in-flight source write completed.
  db.prepare("UPDATE ai_proposals SET status = 'needs_review' WHERE status = 'applying'").run();
}

async function keyFor(ai) {
  if (ai.apiKeyFile) return (await readFile(ai.apiKeyFile, 'utf8')).trim();
  return ai.apiKey ?? '';
}

function providerConfig(config) {
  const ai = config.ai ?? {};
  return {
    baseUrl: ai.baseUrl ?? process.env.ITHOMIINI_AI_BASE_URL ?? 'https://api.openai.com/v1',
    model: ai.model ?? process.env.ITHOMIINI_AI_MODEL ?? '',
    apiKeyFile: ai.apiKeyFile ?? process.env.ITHOMIINI_AI_API_KEY_FILE,
    apiKey: ai.apiKey ?? process.env.ITHOMIINI_AI_API_KEY,
    transcriptionModel: ai.transcriptionModel ?? process.env.ITHOMIINI_AI_TRANSCRIPTION_MODEL,
    transcriptionMode:
      ai.transcriptionMode ??
      process.env.ITHOMIINI_AI_TRANSCRIPTION_MODE ??
      (String(ai.baseUrl ?? process.env.ITHOMIINI_AI_BASE_URL ?? '').includes('openrouter.ai') ? 'chat' : 'endpoint'),
    visionModel: ai.visionModel ?? process.env.ITHOMIINI_AI_VISION_MODEL,
  };
}

function endpoint(ai, path) {
  const base = new URL(ai.baseUrl.endsWith('/') ? ai.baseUrl : `${ai.baseUrl}/`);
  if (
    base.protocol !== 'https:' &&
    !(base.protocol === 'http:' && ['localhost', '127.0.0.1', '[::1]'].includes(base.hostname))
  )
    throw new Error('AI endpoint must use HTTPS or local HTTP');
  return new URL(path, base).toString();
}

async function providerFetch(ai, path, body, multipart = false, timeoutMs = 45000) {
  const key = await keyFor(ai);
  if (!key || !ai.model) throw new Error('AI provider is not configured');
  const response = await fetch(endpoint(ai, path), {
    method: 'POST',
    headers: { Authorization: `Bearer ${key}`, ...(multipart ? {} : { 'Content-Type': 'application/json' }) },
    body: multipart ? body : json(body),
    signal: AbortSignal.timeout(timeoutMs),
  });
  if (!response.ok) throw new Error(`AI provider returned HTTP ${response.status}`);
  const payload = await response.json();
  return payload;
}

async function complete(ai, messages, tools = TOOLS, model = ai.model, timeoutMs) {
  const payload = await providerFetch(
    { ...ai, model },
    'chat/completions',
    {
      model,
      messages,
      ...(tools?.length ? { tools, tool_choice: 'auto' } : {}),
    },
    false,
    timeoutMs,
  );
  const message = payload?.choices?.[0]?.message;
  if (!message || (typeof message.content !== 'string' && !Array.isArray(message.tool_calls)))
    throw new Error('AI provider returned no message');
  return message;
}

/**
 * A butterfly's death as a proposal's table marks it on its ID, read from the sheet's copy each time
 * the table is built (so a page matched again keeps it), for the person to mark those lines in the
 * paper notebook: `sheetDeath` when its Insectary_data row already has a Death_date (context rows
 * too), `diesHere` when this proposal gives it one (an applied proposal: the one it wrote).
 */
export function deathMark(change, record, open) {
  if (change.sheet !== 'Insectary_data' || change.placeholder) return null;
  const sheet = record?.values ?? {};
  const own = change.context ? {} : (change.values ?? {});
  const dies = () => ({ diesHere: { date: own.Death_date, cause: isNone(own.Death_cause) ? (sheet.Death_cause ?? null) : own.Death_cause } });
  if (!open && !isNone(own.Death_date)) return dies();
  if (!isNone(sheet.Death_date)) return { sheetDeath: { date: sheet.Death_date, cause: sheet.Death_cause ?? null } };
  return isNone(own.Death_date) ? null : dies();
}

function recordSource(record) {
  return {
    id: record.id,
    type: 'record',
    sheet: record.sheet,
    row: record.row,
    version: record.version,
    label: record.label,
    sourceUrl: record.sourceUrl ?? null,
  };
}

/** A value of a sheet's column as the assistant reads it: dates as YYYY-MM-DD. */
const readable = (sheet, field, value) =>
  moduleMap.get(sheet)?.fields.find(f => f.key === field)?.type === 'date' && typeof value === 'number' ? isoDate(value) : value;

/**
 * The assistant: its tools (MCP, for T3 Code's chats) and the app's routes for proposals.
 * `role`: 'main' in the app's own thread (everything); 'tools' in the tools' worker
 * (server/assistant-worker.mjs), which only answers tool calls over a StoreReader and tells the app
 * through `onChanged` whose proposals changed; 'views' in the views' worker, which only builds the
 * proposals as Cambios propuestos shows them (listedViews). The workers leave the database's
 * set-up, the watchers of syncs and saves, and the sheets' copy to the app.
 */
export function createAssistant({ store, config = {}, role = 'main', onChanged = null, invitations = null, docReview = null }) {
  if (!store?.db) throw new Error('Assistant requires store.db');
  const db = store.db;
  const inWorker = role !== 'main';
  if (!inWorker) init(db);
  const ai = providerConfig(config);
  const reports = createReports({ store, config });
  const knowledge = createKnowledge(config);
  // What a proposal's formula cells will give once applied (server/formula-gives.mjs).
  const formulaReader = createFormulaReader(store);
  // The sheets' copy that `query` reads (server/replica.mjs), where the app keeps one.
  const sheetsCopy = !inWorker && config.sheetsCopyPath ? createSheetsCopy({ store, path: config.sheetsCopyPath, ...config.sheetsCopy }) : null;
  const queries = sheetsCopy ? createQueryRunner({ path: sheetsCopy.path, ...config.sheetsQuery }) : null;
  // The chats of T3 Code (its state and trace log, read-only): which one made a proposal, which one is open.
  const t3 = config.t3Chats ?? (config.t3?.home ? createT3Chats({ home: config.t3.home }) : null);
  // The people's T3 workspaces (<workspaces>/<username>, scripts/t3-provision.mjs): beside the database by default.
  const workspaces = config.t3Workspaces ?? (config.databasePath ? join(dirname(config.databasePath), 't3-workspaces') : null);
  // Invitations sent from a chat (invite_person): the app's own (server/index.mjs), or made here with the
  // server's mailer. Only the app's thread sends them (server/assistant-host.mjs MAIN_TOOLS).
  const invites = () => (invitations ??= createInvitations(store, mailerFromEnv()));
  // Photo_links against Google Drive (sync_photo_links): read and written by the app's thread only.
  const photoLinks = inWorker ? null : createPhotoLinksTool({ store, config, show: (reading, context) => showSync(reading, context), tell: (id, progress, card) => syncProgress(id, progress, card) });
  // The batches open in people's «Fotos» tabs (rename_photos_*): the tabs talk to the app's thread.
  // The weekly meeting's document proposals (server/meeting-doc.mjs): the lab's simulated Drive, or Google with the project account.
  const meetingDocs = inWorker
    ? null
    : (() => {
        const md = config.meetingDocs ?? {};
        const backend = md.backend
          ?? (md.simDir ? meetingSim({ dir: md.simDir, templateId: md.templateId, folders: md.folders?.length ? md.folders : [md.folderId], publicUrl: config.publicUrl })
            : md.google && !store.localMode && config.driveCredentialsFile ? meetingGoogle({ token: driveToken(config.driveCredentialsFile) }) : null);
        // The pictures beside the database by default (meeting-docs/), as the rack reports are.
        const pictureDir = md.pictureDir ?? (config.databasePath && config.databasePath !== ':memory:' ? join(dirname(config.databasePath), 'meeting-docs') : null);
        return createMeetingDocs({ db, backend, config: { ...md, pictureDir, knowledgeRoots: config.knowledgeRoots ?? [], publicUrl: config.publicUrl, basePath: config.basePath } });
      })();
  const renamePhotos = inWorker ? null : createRenamePhotos({ store, space: () => photoLinks.space(), ...(config.renamePhotos ?? {}) });
  // Photos uploaded to Drive without being renamed, read here (the app's thread: it reads Drive and runs the reader).
  const personContext = user => ({ threadId: namedThread(user, 'Photo_links'), user, person: true });
  const identifier = inWorker ? null : (config.identifier ?? createIdentifier({ dir: config.identifierDir ?? null, ...(config.identifierOptions ?? {}) }));
  const drivePhotos = inWorker
    ? null
    : createDrivePhotos({
        store,
        config,
        readerDir: config.photoReaderDir ?? null,
        cacheDir: config.drivePhotosCache ?? null,
        reader: config.photoReader ?? null,
        // The AI Identifier (identify_species): one process for the app, started with the first photo.
        identifier,
        // «Aplicar» on a batch: its changes as a plan of organize_photos, started at once (the person pressed it).
        organize: async (operations, user) => {
          const out = await photoLinks.organize({ operations }, user, personContext(user));
          if (out.error) return out;
          const started = await photoLinks.apply(out.plan, user);
          return started.error ? started : { plan: out.plan, link: out.link };
        },
        show: (batch, context) => showPhotos(batch, context),
        tell: batch => photosProgress(batch),
      });
  // The species in each photo of a Wikiloc walk, read in the background for the walk's proposal (Monitoreo → Importar).
  const walkIds = inWorker ? null : createWalkIds({ store, identifier, onRead: walkId => markWalkReadings(walkId) });
  // Butterflies' photos beside the chat (show_photos): a card that only shows.
  const gallery = createGallery({ store, show: (card, context) => showGallery(card, context) });
  // maps_snapshot's pictures and basemap tiles; the maps tools' cache (Ecuador's outlines, photos to send, credits, plant records): beside the photo
  // cache (none for an in-memory database).
  const mapsBase = config.photoCacheDir || photoCacheDir({}, db?.location?.() ?? null);
  const mapsTools = createMapsTools({
    store,
    snapshotDir: mapsBase ? `${mapsBase}/map-snapshots` : null,
    cacheDir: mapsBase ? `${mapsBase}/maps-cache` : null,
    // taxon_photos shows the project's own clutch photos (eggs and larvae) from where the app keeps them.
    clutchPhotoDir: config.clutchPhotoDir || clutchPhotoFolder({}, db?.location?.() ?? null),
    ...(config.mapsTools ?? {}),
  });
  // weather_forecast: Open-Meteo's answers kept an hour.
  const weather = createWeatherTool({ store, ...(config.weatherTool ?? {}) });
  // whatsapp_search: the groups' copy from Franz's PC (tools/whatsapp/search-export.mjs), beside the database.
  const waSearch = createWhatsAppSearch({ path: config.waSearchPath ?? null, db });
  // The photo archive's fixes: database edits here, Drive changes on a separate reviewable plan.
  const curation = createCuration({
    store,
    getProposal: id => anyProposal(id),
    planAvailable: id => !!photoLinks?.rows(id),
    show: (card, context) => showGallery(card, context),
    organize: async (operations, user, card) => {
      if (!photoLinks) return { error: 'Call it again in a moment.' };
      const out = await photoLinks.organize({ operations }, user, { threadId: card.thread_id, user, person: true });
      if (out.error) return out;
      // The plan's card beside the card it came from, in the same chat.
      db.prepare('UPDATE ai_proposals SET t3_thread = ?, t3_title = ? WHERE id = ?').run(card.t3_thread ?? null, card.t3_title ?? null, out.plan);
      // The person pressed «Aplicar» on the curation card: the plan starts at once, its own card shows it going.
      const started = photoLinks.apply(out.plan, user);
      return { status: started.error ? 'planned' : 'started', plan: out.plan, link: out.link, changes: out.changes, ...(started.error ? { startError: started.error } : {}) };
    },
    update: (id, card, status) => {
      const r = anyProposal(id);
      if (!r) return;
      const at = now();
      db.prepare(
        `UPDATE ai_proposals SET sync_json = ?, status = ?, revision = revision + 1, updated_at = ?${status === 'applied' ? ', applied_at = ?' : ''} WHERE id = ?`,
      ).run(json(card), status, at, ...(status === 'applied' ? [at] : []), id);
      changed(r.owner_id);
    },
  });
  // The public sites' updates on GitHub (update_websites).
  const rackTools = createRackTools({ store, config, ...(config.rackReadPhoto ? { readPhoto: config.rackReadPhoto } : {}) });
  const siteUpdates = inWorker ? null : createSiteUpdates({ passwordFile: config.siteUpdatePasswordFile ?? null, ...(config.siteUpdates ?? {}) });
  /** A note in the person's conversation (T3 Code, Revisión de datos) of the proposals made there. */
  const insertMessage = (threadId, role, content, sources = [], results = [], proposals = []) => {
    const at = now();
    db.prepare(
      'INSERT INTO ai_messages (id,thread_id,role,content,sources_json,results_json,proposals_json,created_at) VALUES (?,?,?,?,?,?,?,?)',
    ).run(randomUUID(), threadId, role, content, json(sources), json(results), json(proposals), at);
    db.prepare('UPDATE ai_threads SET updated_at = ? WHERE id = ?').run(at, threadId);
  };

  /** A row as the model sees it: every value (formula cells computed), dates readable, the formulas worth reading. */
  const compact = (record, options) => compactRecord(record, options);

  /** find_records (server/records-tool.mjs): the rows it returns can be cited. */
  function findRows(args, context) {
    const out = findRecords(store, args);
    for (const row of out.found ?? out.rows ?? []) {
      const record = store.getRecord(Array.isArray(row) ? row[0] : row.id);
      if (!record) continue;
      context.records.set(record.id, record);
      context.sources.set(record.id, recordSource(record));
    }
    return out;
  }

  /** describe_sheet's latest rows, at most. */
  const LATEST_ROWS = 10;
  /**
   * What the latest 1,500 rows in use of a sheet hold: how many they are, the last one's row, per column
   * how many have a formula and the typed texts with their counts, and the latest filled rows. Kept while
   * the sheet stays as it is.
   */
  const recentKept = new Map();
  function recentRows(mod) {
    const stamp = sheetStamp(db, mod.id);
    const hit = recentKept.get(mod.id);
    if (hit?.stamp === stamp) return hit;
    const out = { stamp, rows: 0, lastRow: null, formulas: new Map(), options: new Map(), filled: [] };
    // Typed cells: the pre-made rows hold only formulas, in some sheets also one default (Father_Split_tube "No").
    const typed = record =>
      Object.entries(record.values ?? {}).filter(([key, value]) => !record.formulas?.[key] && value !== null && value !== '').length;
    for (const row of db
      .prepare('SELECT * FROM records WHERE sheet = ? AND missing = 0 AND observed = 1 AND row_num > 0 ORDER BY row_num DESC LIMIT 1500')
      .iterate(mod.id)) {
      const record = store.hydrate(row);
      out.rows++;
      out.lastRow ??= record.row;
      for (const key of Object.keys(record.formulas ?? {})) out.formulas.set(key, (out.formulas.get(key) ?? 0) + 1);
      for (const [key, value] of Object.entries(record.values ?? {}))
        if (typeof value === 'string' && value && !record.formulas?.[key]) {
          const seen = out.options.get(key) ?? out.options.set(key, new Map()).get(key);
          seen.set(value, (seen.get(value) ?? 0) + 1);
        }
      if (out.filled.length < LATEST_ROWS && typed(record) >= 2) out.filled.push(record);
    }
    recentKept.set(mod.id, out);
    return out;
  }

  /** describe_sheet: the sheet's columns (only `columns` when given) and, when asked, its `latestRows` filled rows. */
  function describeSheet(args) {
    const mod = moduleMap.get(String(args.module ?? args.sheet ?? ''));
    if (!mod) return { error: `Unknown sheet ${clip(args.module ?? args.sheet, 60)}; the sheets: ${[...moduleMap.keys()].join(', ')}` };
    let only = null;
    if (args.columns !== undefined) {
      const asked = Array.isArray(args.columns) ? args.columns : [args.columns];
      const named = columnKeys(mod, asked.map(String));
      if (named.error) return { error: `columns: ${named.error}` };
      only = new Set(named.keys);
    }
    const latest = Math.min(Math.max(Math.trunc(Number(args.latestRows) || 0), 0), LATEST_ROWS);
    const { rows, lastRow, formulas, options, filled } = recentRows(mod);
    // The sheet's own dropdown lists (from the Lists sheet): what a cell may hold. Long ID lists
    // (CAM pools, tubes) are summarised: how many, the first and the last.
    const lists = listOptions(store, mod.id);
    const allowedOf = key => {
      const list = lists[key];
      if (!list) return null;
      const values = [...list.values];
      const head = { strict: list.strict, source: list.source };
      if (values.length <= 60) return { ...head, values };
      // IDs like CAM079935: their consecutive runs (the pools), newest first; anything else apart.
      const ids = values.map(v => /^([A-Z]{2,4})(\d{4,})$/.exec(String(v).trim())).filter(Boolean);
      if (ids.length < values.length * 0.8)
        return { ...head, count: values.length, examples: values.slice(0, 10) };
      const width = new Map();
      for (const m of ids) width.set(m[1], Math.max(width.get(m[1]) ?? 0, m[2].length));
      const name = (prefix, n) => `${prefix}${String(n).padStart(width.get(prefix), '0')}`;
      const sorted = ids.map(m => [m[1], Number(m[2])]).sort((a, b) => a[0].localeCompare(b[0]) || a[1] - b[1]);
      const runs = [];
      for (const [prefix, n] of sorted) {
        const last = runs.at(-1);
        if (last && last.prefix === prefix && n === last.to + 1) last.to = n;
        else runs.push({ prefix, from: n, to: n });
      }
      const big = runs.filter(r => r.to - r.from >= 19).sort((a, b) => b.to - a.to);
      return {
        ...head,
        count: values.length,
        ranges: big.slice(0, 12).map(r => `${name(r.prefix, r.from)}–${name(r.prefix, r.to)}`),
        ...(big.length > 12 ? { olderRanges: big.length - 12 } : {}),
        ...(runs.length > big.length ? { looseIds: runs.length - big.length } : {}),
        ...(values.length > ids.length ? { otherValues: values.filter(v => !/^[A-Z]{2,4}\d{4,}$/.test(String(v).trim())).slice(0, 5) } : {}),
      };
    };
    // The values in use, or for free text (notes) the most used few and how many there are.
    const inUse = seen => {
      const values = [...seen.keys()];
      if (values.join('').length <= 300) return { values };
      const examples = [...seen].sort((a, b) => b[1] - a[1]).slice(0, 3);
      return { distinct: values.length, examples: examples.map(([v]) => (v.length > 100 ? `${v.slice(0, 100)}…` : v)) };
    };
    // Columns the app's Google account cannot edit (protected ranges, read with each sync), at the row a
    // new row would take; and those proposals never write (manifests, racks, the block after the notes).
    const nextRow = (lastRow ?? 1) + 1;
    const locked = protectedFields(db, mod.id, nextRow, sheetColumns(mod.id));
    const out = {
      sheet: mod.id,
      columns: mod.fields
        .filter(f => !only || only.has(f.key))
        .map(f => {
          const seen = options.get(f.key);
          const allowed = allowedOf(f.key);
          return {
            key: f.key,
            type: f.type,
            ...((formulas.get(f.key) ?? 0) > rows / 2 ? { formula: true } : {}),
            ...(locked.has(f.key) ? { protected: true } : isNotWritten(mod.id, f.key) ? { notWritten: true } : {}),
            ...(allowed ? { allowed } : seen && seen.size <= 30 ? inUse(seen) : {}),
          };
        }),
      ...(latest
        ? {
            latestRows: filled
              .slice(0, latest)
              .map(r => compact(r, { formulaColumns: false, inSheet: true, fields: only })),
          }
        : {}),
    };
    // Within one answer: the columns' lists cut first (a sheet of long dropdown lists).
    const more = kept =>
      kept < out.columns.length
        ? { truncated: true, next: `Columns from ${out.columns[kept].key} on not shown: ask for them with columns` }
        : {};
    return fitList(out, 'columns', RESULT_BUDGET - 500, more).out;
  }

  /**
   * Columns that are formulas in the next unused (pre-made) row of a sheet: a new row leaves them.
   * Insectary_data's ID is the exception: a new row names its Insectary ID, which picks the
   * pre-made row whose ID formula gives it (made when needed); the formula stays.
   */
  function createFormulaFields(sheet) {
    const fields = newRowFormulaFields(store, sheet);
    if (sheet === 'Insectary_data') fields.delete('Insectary_ID');
    return fields;
  }

  /** A sheet's columns (field → index), by the header read last. */
  const sheetColumns = sheet =>
    store.layouts?.get(sheet)?.columns ?? new Map(moduleMap.get(sheet)?.fields.map(f => [f.key, f.column]) ?? []);

  /** A column whose formula the team copies down (server/formula-patterns.mjs). */
  const patternedColumn = (sheet, field) => sheetPatterns(store, sheet).some(p => p.field === field);

  /**
   * Whether a formula reads its own sheet beyond its row (Data_entry_order reads the row above):
   * what it gives in a row not written yet depends on the rows written before it.
   */
  function readsOtherRows(sheet, formula, row) {
    let tree;
    try {
      tree = parseFormula(relativeFormula(formula, row));
    } catch {
      return true;
    }
    const own = node => !node.sheet || node.sheet === sheet;
    const walk = node => {
      if (!node || typeof node !== 'object') return false;
      if (node.t === 'ref' && own(node) && node.row && ('rel' in node.row ? node.row.rel !== 0 : node.row.abs !== row)) return true;
      if (node.t === 'range' && own(node)) return true;
      return [node.a, node.b, ...(node.args ?? [])].some(walk);
    };
    return walk(tree);
  }

  /**
   * The row a new row of the proposal goes into, with the formulas it will hold: the pre-made
   * row's, and where that row has none, the column's usual formula for rows of its kind (the save
   * writes it there: server/batch.mjs). `k`: the how-manieth new row of its sheet in the proposal
   * (they take consecutive rows). Null when nothing there is a formula.
   */
  function newRowTarget(change, k = 0) {
    const premade = premadeRecordOf(change, k);
    if (change.sheet === 'Insectary_data') return premade;
    const row = premade?.row ?? nextFreeRow(change.sheet) + k;
    const own = premade?.formulas ?? {};
    const filled = premade?.values ?? {};
    const fills = newRowFormulas(store, change.sheet, row, { ...filled, ...(change.values ?? {}) });
    const added = Object.entries(fills).filter(([f]) => !own[f] && (filled[f] === null || filled[f] === undefined || filled[f] === ''));
    if (!premade && !added.length) return null;
    return { ...(premade ?? { id: null, sheet: change.sheet, row, values: {} }), formulas: { ...own, ...Object.fromEntries(added) } };
  }

  /** The first row after a sheet's last row in use: where its new rows go (server/batch.mjs addCreates). */
  const nextFreeRow = sheet =>
    (db.prepare('SELECT max(row_num) n FROM records WHERE sheet=? AND missing=0 AND observed=1 AND row_num<2000000000').get(sheet).n ||
      (moduleMap.get(sheet)?.headerRow ?? 1)) + 1;

  /**
   * Values a proposal row types into formula cells (`fields`, of `target`: the record whose
   * formulas the row keeps), weighed against what each formula gives with the row's values, as
   * Insectary_data's SPECIES is: `values` loses those left to the formula. Returns
   * { left: [{ field, value, why, gives }], over: [{ field, value, gives }] }:
   *  - why 'same': the formula gives it (spacing and capitals aside); 'protected': a column the
   *    app's account cannot write there; 'formula': a placeholder (NA), a column without a usual
   *    formula, or what the formula gives cannot be told here;
   *  - over: the formula would give another value: written over it, a doubtful cell to look at.
   */
  function weighFormulaCells(sheet, values, target, fields, { create = false } = {}) {
    const left = [];
    const over = [];
    if (!target || !fields.length) return { left, over };
    const locked = protectedFields(db, sheet, target.row, sheetColumns(sheet));
    let evaluated = null;
    const gives = () => (evaluated ??= rowFormulaGives({ create, sheet, values: { ...values } }, target));
    for (const field of fields) {
      const value = values[field];
      const formula = target.formulas?.[field];
      if (locked.has(field)) left.push({ field, value, why: 'protected' });
      else if (
        !formula ||
        isPlaceholder(value) ||
        isNone(value) ||
        !patternedColumn(sheet, field) ||
        (create && readsOtherRows(sheet, formula, target.row))
      )
        left.push({ field, value, why: 'formula' });
      else {
        const { gives: all, fallback } = gives();
        if (fallback.includes(field) || !(field in all)) left.push({ field, value, why: 'formula' });
        else if (sameAsFormula(all[field] ?? '', value)) left.push({ field, value, why: 'same', gives: all[field] });
        else over.push({ field, value, gives: all[field] ?? null });
      }
    }
    for (const { field } of left) delete values[field];
    return { left, over };
  }

  /** What the table says beside a cell left to its formula, and on one typed over it (a doubt). */
  const leftHint = l => {
    const value = isNone(l.value) ? msg('vacío') : showValue(l.field, l.value);
    return l.why === 'protected'
      ? msg('«{value}» no se escribe: columna protegida en la hoja', { value })
      : l.why === 'same'
        ? msg('«{value}» es lo que da la fórmula: se deja la fórmula', { value })
        : msg('«{value}» no se escribe: la columna es una fórmula', { value });
  };
  /** The doubts and hints of a row's weighed formula cells, as the change keeps them. */
  function formulaMarks({ left, over }) {
    const out = {};
    if (over.length)
      out.doubts = Object.fromEntries(
        over.map(o => {
          const m = msg('La fórmula daría «{value}»', { value: isNone(o.gives) ? msg('vacío') : showValue(o.field, o.gives) });
          return [o.field, { alternatives: isNone(o.gives) ? [] : [o.gives], reason: m.text, reasonMsg: m.msg, formula: true }];
        }),
      );
    if (left.length)
      out.hints = Object.fromEntries(
        left.map(l => {
          const m = leftHint(l);
          return [l.field, { text: m.text, msg: m.msg, formula: true }];
        }),
      );
    if (left.length) out.formulaLeft = left.map(({ field, why }) => ({ field, why }));
    return out;
  }

  /**
   * What a formula column will give once a row's `values` are written (`record`:
   * the existing row, null for a new one): SPECIES follows the clutch the row
   * takes. Undefined when the column is no formula there or it cannot be told.
   */
  function formulaWillGive(sheet, field, values, record) {
    const formula = record ? !!record.formulas?.[field] : createFormulaFields(sheet).has(field);
    if (!formula || !TYPED_OVER_FORMULA[sheet]?.has(field)) return undefined;
    // The row's own formula, worked out with the row's values (server/formula-gives.mjs): nothing or an
    // error (a clutch not in Insectary_stocks yet) is null, so a value typed there is written.
    const target = record ?? premadeRecordOf({ create: true, sheet, values });
    if (target?.formulas?.[field]) {
      const { gives, fallback } = rowFormulaGives({ create: !record, sheet, values: { ...values, [field]: values[field] ?? null } }, target);
      if (!fallback.includes(field) && field in gives) return isNone(gives[field]) || isFormulaError(gives[field]) ? null : gives[field];
    }
    const clutch = values['CLUTCH NUMBER'];
    const moved = clutch !== undefined && comparable(clutch) !== comparable(record?.values?.['CLUTCH NUMBER'] ?? null);
    if (field === 'SPECIES' && sheet === 'Insectary_data' && (moved || !record))
      return isNone(clutch) ? undefined : (notebooks.speciesOfClutch(clutch) ?? undefined);
    return record && !moved ? (record.values?.[field] ?? null) : undefined;
  }

  /**
   * A new row for a proposal, checked now as the save will check it (strict lists,
   * IDs already used), so the assistant can correct it before the person sees it.
   */
  function proposedRow(candidate, index, ids, clientId = randomUUID()) {
    const at = `newRows[${index}]`;
    const sheet = String(candidate?.sheet ?? '');
    if (!moduleMap.has(sheet)) return { error: `${at}: unknown sheet ${clip(sheet, 60)}` };
    const raw = candidate.values;
    if (!raw || typeof raw !== 'object' || Array.isArray(raw) || !Object.keys(raw).length || Object.keys(raw).length > 80)
      return { error: `${at}: invalid values` };
    const formula = Object.keys(raw).find(key => isFormulaValue(raw[key]) && !isSumField(sheet, key));
    if (formula) return { error: `${at}: ${formula}: a new row keeps its pre-made row's formulas; write a formula in an existing row (changes or bulk)` };
    let values;
    try {
      values = validateValues(sheet, withSheetTimes(raw));
    } catch (e) {
      return { error: `${at}: ${e.message}` };
    }
    const unwritten = Object.keys(values).find(key => isNotWritten(sheet, key));
    if (unwritten) return { error: `${at}: ${notWrittenWhy(sheet, unwritten)}` };
    // A count kept as a sum (=12+15) goes into the new row over its pre-made formula; other formulas stay.
    for (const [key, value] of Object.entries(values)) if (value?.formula && isSumField(sheet, key)) values[key] = value.formula;
    const formulas = createFormulaFields(sheet);
    const kept = key => isSumField(sheet, key) && values[key] !== null;
    for (const key of Object.keys(values)) if (values[key] === null) delete values[key];
    // The row's formula cells (its pre-made row's, and the column's usual formula for rows of its
    // kind, which the save writes there: server/formula-patterns.mjs): a value typed there is left
    // to the formula when it gives the same, or when the column is protected; another one is
    // written over it, doubtful. Insectary_data's SPECIES and Collection_location: left to theirs.
    const target = newRowTarget({ create: true, sheet, values });
    const typedOver = key => !!TYPED_OVER_FORMULA[sheet]?.has(key) && formulas.has(key);
    const weighed = weighFormulaCells(
      sheet,
      values,
      target,
      Object.keys(values).filter(
        key =>
          !kept(key) &&
          !typedOver(key) &&
          !(sheet === 'Insectary_data' && key === 'Insectary_ID') &&
          (formulas.has(key) || !!target?.formulas?.[key]),
      ),
      { create: true },
    );
    const dropped = [...Object.keys(values).filter(typedOver), ...weighed.left.map(l => l.field)];
    for (const key of Object.keys(values)) if (typedOver(key)) delete values[key];
    if (!Object.keys(values).length) return { error: `${at}: the new row has no values` };
    const marks = formulaMarks(weighed);
    const lists = listOptions(store, sheet);
    for (const [field, value] of Object.entries(values)) {
      const problem = lists[field]?.strict && listProblem(lists, field, value);
      if (problem) return { error: `${at}: ${problem}` };
    }
    for (const [field, value, key] of uniqueKeys(sheet, values)) {
      const holder = ids.used().get(key)?.[0];
      if (holder) return { error: `${at}: ${value} is already used in ${holder.sheet} row ${holder.row}` };
      if (ids.proposed.has(key)) return { error: `${at}: ${value} appears twice in this proposal` };
      ids.proposed.add(key);
    }
    const held = heldByEntry(sheet, values);
    if (held) return { error: `${at}: ${held}` };
    if (sheet === 'Insectary_data' && values.Insectary_ID !== undefined) {
      values.Insectary_ID = String(values.Insectary_ID).trim().toUpperCase();
      // A suffixed ID (W2B.2): the second butterfly given an ID, in a row inserted below that ID's rows.
      const duplicate = duplicateIdRow(store, values.Insectary_ID);
      if (duplicate?.problem) return { error: `${at}: ${DUPLICATE_PROBLEMS[duplicate.problem](duplicate)}` };
      // Refused now, not at «Aplicar»: protected columns the app's account cannot edit reach that row.
      if (duplicate && rowInsertLocked(db, sheet, duplicate.anchor.row + 1)) return { error: `${at}: ${insertRefused(sheet, duplicate, values)}` };
      if (!duplicate && !insectaryIdRow(store, values.Insectary_ID))
        return {
          error: `${at}: ${values.Insectary_ID} is not a free Insectary ID (an empty pre-made row's, one the ID series reaches next, or a suffixed one like W2B.2 for a second butterfly with an ID already used)`,
        };
    }
    const identity = moduleMap.get(sheet).identityFields.map(key => values[key]).find(isIdValue);
    const time = clockOf(Object.entries(raw).find(([key]) => TIME_FIELD.test(key))?.[1]);
    return {
      change: {
        create: true,
        sheet,
        clientId,
        recordId: null,
        row: null,
        label: clip(identity ?? ([values.SPECIES, time].filter(Boolean).join(' ') || labelFor(sheet, values)), 80),
        before: {},
        values,
        // Written over the formula of its pre-made row (the column's usual one is then not written).
        replaceFormula: weighed.over.map(o => o.field),
        note: clip(candidate.note, 300),
        ...(candidate.highlight === true ? { highlight: true } : {}),
        ...(dropped.length ? { dropped } : {}),
        ...marks,
      },
    };
  }

  /**
   * A tool's answer with what it should know about Google: the workbook not answering normally
   * (saves wait in the app, server/outbox.mjs), and Emergidos/Clutches entries kept in the app
   * (server/staged.mjs; the `staged` table of `query`). Unchanged when all is normal.
   */
  function withGoogle(out) {
    if (!out || typeof out !== 'object' || Array.isArray(out) || !store.googleState) return out;
    const { workbook, outbox, staged } = store.googleState();
    const kept = staged.staged + staged.sent;
    return {
      ...out,
      ...(workbook.state !== 'ok' || outbox.waiting
        ? {
            google: {
              workbook: workbook.state,
              since: workbook.since,
              waitingSaves: outbox.waiting,
              note: 'Google Sheets is not answering normally (the workbook recalculates for minutes after edits). Saves and applied proposals are kept in the app and written in order when it answers: do not apply again, deploy or restart meanwhile.',
            },
          }
        : {}),
      ...(kept
        ? {
            staged: `${kept} Emergidos/Clutches changes are kept in the app, not in the sheet yet (query: table staged). Their Insectary IDs, CAMs, tubes and clutch numbers are taken.`,
          }
        : {}),
    };
  }

  /**
   * An identifier of these values (Insectary ID, CAM, tube, clutch number) held by an Emergidos or
   * Clutches entry not in the sheet yet, or a save waiting for Google (server/claims.mjs): why, or null.
   */
  function heldByEntry(sheet, values) {
    for (const c of claimsOf(sheet, values)) {
      const holder = claimHolder(db, c.kind, c.value);
      if (holder)
        return `${c.value} is held by ${holder.name}'s entry in the app, not in the sheet yet (Emergidos/Clutches, or a save waiting for Google): use another ${c.kind === 'insectary' ? 'Insectary ID (the next free one)' : c.kind}, or ask the person`;
    }
    return null;
  }

  /** The IDs of a new row that must not be used elsewhere: [field, value, key] (tubes across the workbook). */
  const uniqueKeys = (sheet, values) =>
    Object.entries(values)
      .filter(([field, value]) => isUnique(sheet, field) && isIdValue(value))
      .map(([field, value]) => [field, value, `${TUBE_FIELD.test(field) ? 'tube' : `${sheet}:${field}`}\u0000${String(value).trim()}`]);

  /**
   * A row the app's account may not insert (premade.mjs rowInsertLocked): PAS inserts it by hand, a
   * proposal fills it; its values (dates as dates) tab-separated in the sheet's column order, ready to paste.
   */
  function insertRefused(sheet, duplicate, values) {
    const columns = sheetColumns(sheet);
    const isDate = field => moduleMap.get(sheet)?.fields.find(f => f.key === field)?.type === 'date';
    const cells = Object.entries(values)
      .filter(([field]) => columns.has(field))
      .map(([field, value]) => [columns.get(field), String(isDate(field) && typeof value === 'number' ? isoDate(value) : (value ?? '')).replace(/\s+/g, ' ')])
      .sort((a, b) => a[0] - b[0]);
    const first = cells[0]?.[0] ?? 0;
    const line = Array.from({ length: (cells.at(-1)?.[0] ?? first) - first + 1 }, () => '');
    for (const [column, value] of cells) line[column - first] = value;
    return (
      `the app cannot insert a row in ${sheet}: protected columns reach that row. ` +
      `Ask PAS to insert it by hand in Google Sheets below row ${duplicate.anchor.row} (${duplicate.anchor.value}, the last row of ${duplicate.base}; or where the notebook puts it) ` +
      `and type ${duplicate.id} in its Insectary_ID; then propose its other values as changes to that row. ` +
      `Its values, tab-separated from column ${colLetter(first)} (to paste before copying formulas into the row): ${line.join('\t')}`
    );
  }

  /** Why a suffixed Insectary ID cannot get its row (premade.mjs duplicateIdRow). */
  const DUPLICATE_PROBLEMS = {
    used: d => `${d.id} is already used in Insectary_data row ${d.rows.join(', ')}`,
    no_base: d => `${d.base} is not in Insectary_data: a suffixed ID (${d.id}) is for a second butterfly with an ID already used`,
    empty_base: d => `the row of ${d.base} is still empty: the butterfly goes in it, without a suffix`,
    repeated: d => `${d.value} is in more than one row (${d.rows.join(', ')}): fix that before adding ${d.id}`,
  };

  const idsFor = () => {
    let index;
    return { proposed: new Set(), used: () => (index ??= uniqueIdIndex(store)) };
  };

  /**
   * The checked rows of a proposal (as the save will check them), or { error }.
   * `ids` is shared when a page is checked one row at a time (IDs repeated between rows).
   * `guards`: an Insectary_data SPECIES typed by hand set to its clutch's species is the formula
   * again, doubtful (speciesFromClutch); off for the fixes the app builds itself.
   */
  function draftChanges(args, ids = idsFor(), maxRows = PROPOSAL_ROWS, { guards = true } = {}) {
    const idsUsed = () => ids.used();
    const edits = Array.isArray(args.changes) ? args.changes : [];
    const creates = Array.isArray(args.newRows) ? args.newRows : [];
    if (!edits.length && !creates.length) return { error: 'Provide changes to existing rows or newRows' };
    if (edits.length + creates.length > maxRows) return { error: tooManyRows(edits.length + creates.length) };
    const changes = [];
    for (const [i, candidate] of creates.entries()) {
      const out = proposedRow(candidate, i, ids);
      if (out.error) return out;
      changes.push(out.change);
    }
    for (const candidate of edits) {
      const old = store.getRecord(String(candidate?.recordId ?? ''));
      if (!old || old.missing) return { error: `Row ${clip(candidate?.recordId, 60)} not found; use find_records` };
      const raw = withSheetTimes(candidate.values);
      if (
        !raw ||
        typeof raw !== 'object' ||
        Array.isArray(raw) ||
        !Object.keys(raw).length ||
        Object.keys(raw).length > 80
      )
        return { error: `Invalid values for ${old.label}` };
      // Formulas written as such ({"formula": "=..."}, `{row}` this row's number): checked apart.
      const formulas = {};
      for (const [key, value] of Object.entries(raw))
        if (isFormulaValue(value) && !isSumField(old.sheet, key)) {
          const checked = checkFormula(old.sheet, value, old.row, store.layouts?.get(old.sheet));
          if (checked.error) return { error: `${old.label}: ${key}: ${checked.error}` };
          formulas[key] = checked.formula;
        }
      let values;
      try {
        values = {
          ...validateValues(old.sheet, Object.fromEntries(Object.entries(raw).filter(([key]) => !(key in formulas)))),
          ...Object.fromEntries(Object.entries(formulas).map(([key, formula]) => [key, { formula }])),
        };
      } catch (e) {
        return { error: `${old.label}: ${e.message}` };
      }
      const before = {},
        replaceFormula = [],
        formulaCells = [];
      const unwritten = Object.keys(values).find(key => isNotWritten(old.sheet, key));
      if (unwritten) return { error: `${old.label}: ${notWrittenWhy(old.sheet, unwritten)}` };
      // A pre-made row someone is registering in Emergidos (kept in the app, not in the sheet yet), or an ID they hold.
      const held = heldByEntry(old.sheet, { ...values, ...(old.sheet === 'Insectary_data' && old.observed === false ? { Insectary_ID: old.values?.Insectary_ID } : {}) });
      if (held) return { error: `${old.label}: ${held}` };
      // Values typed into formula cells of a column whose formula the team copies down (Family,
      // Genus, the lookups…): left to the formula when it gives the same, else written over it, doubtful.
      const plain = Object.fromEntries(Object.entries(values).filter(([key]) => !(key in formulas)));
      const weighed = weighFormulaCells(
        old.sheet,
        plain,
        old,
        Object.keys(plain).filter(
          key =>
            old.formulas?.[key] &&
            !TYPED_OVER_FORMULA[old.sheet]?.has(key) &&
            !TYPED_WHERE_FORMULA_FAILS[old.sheet]?.has(key) &&
            !isSumField(old.sheet, key) &&
            !(old.sheet === 'Insectary_data' && key === 'Insectary_ID') &&
            patternedColumn(old.sheet, key),
        ),
      );
      for (const { field } of weighed.left) delete values[field];
      const overFormula = new Set(weighed.over.map(o => o.field));
      // The Tube 2 medium: typed over its formula in the rows where the formula would not give it
      // (as the app's tabs do: server/batch.mjs TYPED_WHERE_FORMULA_FAILS), left to it in the others.
      let rowGives = null;
      for (const key of Object.keys(values)) {
        if (!old.formulas?.[key] || !TYPED_WHERE_FORMULA_FAILS[old.sheet]?.has(key) || key in formulas) continue;
        const { gives, fallback } = (rowGives ??= rowFormulaGives({ sheet: old.sheet, values: plain }, old));
        if (fallback.includes(key) || !(key in gives) || sameAsFormula(gives[key] ?? '', values[key])) delete values[key];
        else overFormula.add(key);
      }
      const guarded = guards ? speciesFromClutch(old, values, formulas) : null;
      for (const key of Object.keys(values)) {
        if (overFormula.has(key)) {
          replaceFormula.push(key);
          before[key] = old.values?.[key] ?? null;
          continue;
        }
        if (key in formulas) {
          // The same formula already there: nothing to write. Else it goes over the cell's formula or value.
          if (old.formulas?.[key] && sameFormula(old.formulas[key], formulas[key])) {
            delete values[key];
            continue;
          }
          before[key] = old.formulas?.[key] ? { formula: old.formulas[key] } : (old.values?.[key] ?? null);
          // Kept in the proposal as its text, marked: written as a formula (see formulaCells).
          values[key] = formulas[key];
          formulaCells.push(key);
          continue;
        }
        // A count kept as a sum is shown and written as its formula text (=12+15), over the old sum.
        const sum = isSumField(old.sheet, key) ? simpleSum(old.formulas?.[key]) : null;
        if (values[key]?.formula && isSumField(old.sheet, key)) values[key] = values[key].formula;
        if (sum) {
          before[key] = sum;
          continue;
        }
        if (old.formulas?.[key]) {
          // Two butterflies with one ID: this row's ID gets a suffix (W2B → W2B.1), typed over its formula.
          const rename = old.sheet === 'Insectary_data' && key === 'Insectary_ID';
          if (rename) {
            values[key] = String(values[key] ?? '').trim().toUpperCase();
            if (!renamesWithSuffix(old.values?.[key], values[key]))
              return {
                error: `${old.label}: Insectary_ID is calculated by a formula; it only takes a suffix (${old.values?.[key]}.1) to tell apart two butterflies with that ID`,
              };
            const holder = idsUsed().get(`Insectary_data:Insectary_ID\u0000${values[key]}`)?.[0];
            if (holder) return { error: `${old.label}: ${values[key]} is already used in ${holder.sheet} row ${holder.row}` };
          } else if (!TYPED_OVER_FORMULA[old.sheet]?.has(key))
            return { error: `${old.label}: ${key} is calculated by a formula and cannot be changed` };
          // What the formula gives (from the clutch the row will have) is left to it.
          const gives = formulaWillGive(old.sheet, key, values, old);
          if (gives !== undefined && sameAsFormula(gives, values[key])) {
            delete values[key];
            continue;
          }
          replaceFormula.push(key);
        }
        before[key] = old.values?.[key] ?? null;
      }
      if (!Object.keys(values).length) continue;
      if (Object.keys(values).every(key => !formulaCells.includes(key) && comparable(before[key]) === comparable(values[key]))) continue;
      const marks = formulaMarks({ left: weighed.left, over: weighed.over.filter(o => o.field in values) });
      if (guarded && 'SPECIES' in values) marks.doubts = { ...marks.doubts, SPECIES: guarded };
      changes.push({
        recordId: old.id,
        sheet: old.sheet,
        row: old.row,
        label: old.label,
        expectedVersion: old.version,
        before,
        values,
        replaceFormula,
        ...(formulaCells.length ? { formulaCells } : {}),
        note: clip(candidate.note, 300),
        ...(candidate.highlight === true ? { highlight: true } : {}),
        ...marks,
      });
    }
    if (!changes.length) return { error: 'Every proposed value is already in the sheet' };
    return { changes };
  }

  /** What propose_changes says of the rows speciesFromClutch set back to the formula. */
  function speciesAnswer(changes) {
    const rows = changes.flatMap((c, index) => (c.doubts?.SPECIES?.guard && c.sheet === 'Insectary_data' ? [{ index, label: c.label, reason: c.doubts.SPECIES.reason }] : []));
    if (!rows.length) return {};
    return {
      speciesFromClutch: rows.slice(0, 20),
      speciesFromClutchNote:
        "Set to its clutch's species, typed by hand before: what emerged often differs from the clutch on purpose (proceriformis → eurydice). Doubtful cells the person checks; drop them (null) to keep what is typed.",
    };
  }

  /**
   * Identifiers renamed on more than ID_CHANGE_ROWS rows (the columns that must not repeat,
   * verifications.mjs isUnique: CAM_ID, Insectary_ID, tubes): each such cell doubtful, looked at
   * against a photo or the envelope before applying. Where the photos named after a new CAM are
   * in a folder whose other butterflies are from another country or year than the row, or were
   * taken before it was collected, the cell says so. Marks `changes` in place; returns the
   * answer's { idChanges } or {}.
   */
  function guardIdChanges(changes) {
    const renamed = [];
    changes.forEach((c, index) => {
      if (c.create || c.context) return;
      for (const [field, value] of Object.entries(c.values ?? {})) {
        if (!isUnique(c.sheet, field) || c.formulaCells?.includes(field)) continue;
        const was = c.before?.[field];
        if (!isIdValue(was) || same(was, value?.clear ? null : value)) continue;
        renamed.push({ index, change: c, field, was, value: value?.clear ? null : value });
      }
    });
    const rows = new Set(renamed.map(r => r.index));
    if (rows.size <= ID_CHANGE_ROWS) return {};
    const cams = renamed.filter(r => /CAM/i.test(r.field) && isIdValue(r.value));
    let folders = new Map();
    try {
      if (cams.length) folders = photoFoldersOf(store, cams.map(r => r.value), { except: cams.map(r => r.was) });
    } catch (e) {
      console.error('ID changes (photo folders):', e.message);
    }
    // The rows whose photos disagree the same way (the same folder, the same country or year) said once.
    const conflicts = new Map();
    for (const r of renamed) {
      const record = store.getRecord(r.change.recordId);
      const conflict = isIdValue(r.value) ? folderConflict(record, r.value, folders.get(String(r.value).trim().toUpperCase())) : null;
      const m = conflict
        ? msg('{conflict}: mira una foto o el sobre antes de aplicar', { conflict: conflict.m })
        : msg('Cambia el identificador {was}: mira una foto o el sobre antes de aplicar', { was: String(r.was) });
      r.change.doubts = { ...r.change.doubts, [r.field]: { alternatives: [r.was], reason: m.text, reasonMsg: m.msg, guard: true } };
      if (!conflict) continue;
      const group = conflicts.get(conflict.key) ?? conflicts.set(conflict.key, { rows: 0, labels: [], example: conflict.m.text }).get(conflict.key);
      group.rows++;
      if (group.labels.length < 20) group.labels.push(r.change.label);
    }
    return {
      idChanges: {
        rows: rows.size,
        cells: renamed.length,
        note: 'Identifiers changed on many rows: doubtful cells the person checks against a photo or the envelope before applying.',
        ...(conflicts.size ? { conflicts: [...conflicts.values()].slice(0, 10) } : {}),
      },
    };
  }

  /**
   * Where the photos named after `id` disagree with the row it goes in (`places`: photoFoldersOf's
   * for that ID): their folder's butterflies from another country or collected another year, or
   * taken before the row's butterfly was collected or came in: { m: a msg(), key: the kind of
   * disagreement and its folder }, or null.
   */
  function folderConflict(record, id, places) {
    if (!record || !places?.length) return null;
    const v = record.values ?? {};
    const date = record.sheet === 'Collection_data' ? v.Collection_date : [v.Preservation_date, v.Death_date, v.Intro2Insectary_date].find(d => typeof d === 'number');
    const first = record.sheet === 'Collection_data' ? v.Collection_date : v.Intro2Insectary_date;
    const year = typeof date === 'number' ? Number(isoDate(date).slice(0, 4)) : null;
    const country = record.sheet === 'Collection_data' && !isNone(v.Country) ? String(v.Country).trim() : null;
    for (const p of places) {
      const folder = p.folder || '/';
      if (country && p.country && p.country.value !== country)
        return { key: `country\u0000${folder}\u0000${country}`, m: msg('Las fotos {id} están en {folder}, de mariposas de {other} ({n} de {of}); la fila es de {country}', {
          id: String(id),
          folder,
          other: p.country.value,
          n: p.country.n,
          of: p.country.of,
          country,
        }) };
      if (year && p.year && p.year.value !== year)
        return { key: `year\u0000${folder}\u0000${year}`, m: msg('Las fotos {id} están en {folder}, de mariposas colectadas en {other} ({n} de {of}); la fila es de {year}', {
          id: String(id),
          folder,
          other: String(p.year.value),
          n: p.year.n,
          of: p.year.of,
          year: String(year),
        }) };
      if (typeof first === 'number' && typeof p.taken === 'number' && Math.floor(p.taken) < Math.floor(first))
        return { key: `before\u0000${folder}`, m: msg('Las fotos {id} de {folder} se tomaron el {taken}, antes que la fila ({date})', {
          id: String(id),
          folder,
          taken: dayFirst(p.taken),
          date: dayFirst(first),
        }) };
    }
    return null;
  }

  /**
   * An Insectary_data row whose SPECIES was typed over its formula (no formula in the cell), set to
   * its clutch's species: what emerged may differ from the clutch on purpose (proceriformis →
   * eurydice), and the clutch's species is the formula's to give. The column's formula goes back
   * in its place (`formulas`, `values` changed here) when the sheet has a usual one, and the cell
   * is doubtful with the clutch's other butterflies counted by species. Returns that doubt, or null.
   */
  function speciesFromClutch(old, values, formulas) {
    if (old.sheet !== 'Insectary_data' || typeof values.SPECIES !== 'string' || 'SPECIES' in formulas || old.formulas?.SPECIES) return null;
    const typed = old.values?.SPECIES;
    if (isNone(typed) || sameAsFormula(typed, values.SPECIES)) return null;
    const clutch = values['CLUTCH NUMBER'] ?? old.values?.['CLUTCH NUMBER'];
    if (isNone(clutch)) return null;
    const species = notebooks.speciesOfClutch(clutch);
    if (isNone(species) || !sameAsFormula(species, values.SPECIES)) return null;
    const formula = speciesFormulaFor(old, values, species);
    if (formula) {
      formulas.SPECIES = formula;
      values.SPECIES = { formula };
    }
    const siblings = siblingSpecies(old, clutch);
    const vars = { species, clutch: String(clutch).trim(), typed, siblings: siblings || '0' };
    const m = formulas.SPECIES
      ? msg('«{species}» es la especie de su clutch {clutch}: vuelve la fórmula, sobre «{typed}» escrito a mano. Hermanos: {siblings}', vars)
      : msg('«{species}» es la especie de su clutch {clutch}, sobre «{typed}» escrito a mano. Hermanos: {siblings}', vars);
    return { alternatives: [typed], reason: m.text, reasonMsg: m.msg, guard: true };
  }

  /**
   * Insectary_data's SPECIES formula for `old`'s row: the nearest row's that has one, moved to this
   * row, when it gives `species` there (the column is typed over too often to have a usual pattern).
   * Null when none does.
   */
  function speciesFormulaFor(old, values, species) {
    // The rows around first (a few ms), the whole sheet only when none of them has it.
    const nearest = (from, to) =>
      db
        .prepare(
          `SELECT row_num, json_extract(formulas_json, '$.SPECIES') formula FROM records
           WHERE sheet = 'Insectary_data' AND missing = 0 AND row_num BETWEEN ? AND ? AND json_extract(formulas_json, '$.SPECIES') IS NOT NULL
           ORDER BY abs(row_num - ?) LIMIT 1`,
        )
        .get(from, to, old.row);
    const near = nearest(old.row - 300, old.row + 300) ?? nearest(2, 1_999_999_999);
    if (!near?.formula) return null;
    const formula = shiftFormula(near.formula, old.row - near.row_num);
    const { gives, fallback } = rowFormulaGives({ sheet: old.sheet, values: { ...values, SPECIES: formula }, formulaCells: ['SPECIES'] }, old);
    return !fallback.includes('SPECIES') && 'SPECIES' in gives && sameAsFormula(gives.SPECIES ?? '', species) ? formula : null;
  }

  /** The other butterflies of a clutch in Insectary_data by species, most first ("27 proceriformis, 7 eurydice"). */
  function siblingSpecies(record, clutch) {
    const key = String(clutch).trim();
    // A clutch's butterflies by species, read once while the copy is unchanged (a page holds many siblings).
    const version = store.copyVersion?.() ?? null;
    if (siblingCounts.version !== version || version === null) siblingCounts = { version, byClutch: new Map() };
    let all = siblingCounts.byClutch.get(key);
    if (!all) {
      all = db
        .prepare(
          `SELECT json_extract(values_json, '$.SPECIES') species, count(*) n FROM records
           WHERE sheet = 'Insectary_data' AND missing = 0 AND observed = 1
             AND trim(CAST(json_extract(values_json, '$."CLUTCH NUMBER"') AS TEXT)) = ?
           GROUP BY 1`,
        )
        .all(key);
      siblingCounts.byClutch.set(key, all);
    }
    // Without the row itself.
    const own = comparable(record.values?.SPECIES ?? null);
    let skipped = false;
    const rows = all
      .map(r => (!skipped && comparable(r.species) === own && String(record.values?.['CLUTCH NUMBER'] ?? '').trim() === key ? ((skipped = true), { ...r, n: r.n - 1 }) : r))
      .filter(r => r.n > 0 && !isNone(r.species))
      .sort((a, b) => b.n - a.n || String(a.species).localeCompare(String(b.species)));
    // The species' shared words said once: their subspecies tell them apart.
    const words = rows.map(r => String(r.species).trim().split(/\s+/));
    const shared = words.length > 1 && words.every(w => w.length > 2 && w[0] === words[0][0] && w[1] === words[0][1]) ? 2 : 0;
    return rows.map((r, i) => `${r.n} ${words[i].slice(shared).join(' ')}`).join(', ');
  }
  let siblingCounts = { version: null, byClutch: new Map() };

  /**
   * What an answer says of the values a proposal typed into formula cells: those left to the
   * formula and why (`extra`: other columns left out of new rows), and those written over it.
   * `only`: the indexes of the rows to say it of (all when null).
   */
  function formulaAnswer(all, extra = [], only = null) {
    const rows = all.map((c, index) => (only && !only.has(index) ? {} : c));
    const why = { same: 'the formula gives the same', protected: 'protected column, left to the sheet', formula: 'a formula column' };
    const groups = new Map();
    const add = (reason, field) => (groups.get(reason) ?? groups.set(reason, new Set()).get(reason)).add(field);
    for (const c of rows) for (const l of c.formulaLeft ?? []) add(l.why, l.field);
    for (const field of extra) if (![...groups.values()].some(g => g.has(field))) add('formula', field);
    const over = rows.flatMap((c, index) =>
      Object.entries(c.doubts ?? {})
        .filter(([f, d]) => d?.formula && f in (c.values ?? {}))
        .map(([field, d]) => ({ index, label: c.label, field, value: c.values[field], formulaGives: d.alternatives?.[0] ?? null })),
    );
    return {
      ...(groups.size
        ? { leftOut: `Not written, the formula kept: ${[...groups].map(([r, f]) => `${[...f].join(', ')} (${why[r]})`).join('; ')}` }
        : {}),
      ...(over.length
        ? {
            overFormula: over.slice(0, 20),
            overFormulaNote: "Written over the column's formula, which gives another value: doubtful cells the person checks. Drop them (null) when the formula is right.",
          }
        : {}),
    };
  }

  // ------------------------------------------------------------ the same rows in two pending proposals
  /**
   * What tells a proposal row apart for overlaps: the sheet row it edits, and the identifier a new
   * row (or an edit) writes (CLUTCH NUMBER, Insectary_ID, FieldMark_ID): the same eight clutches
   * drafted twice, by two people, are found as well as the same row edited twice.
   */
  function overlapKeys(change) {
    if (!change || change.context || change.placeholder || change.applied) return [];
    const keys = [];
    if (!change.create && change.recordId) keys.push(`row\u0000${change.recordId}`);
    for (const field of OVERLAP_KEYS[change.sheet] ?? []) {
      const value = change.values?.[field];
      if (typeof value !== 'object' && isIdValue(value)) keys.push(`${change.sheet}\u0000${field}\u0000${String(value).trim().toUpperCase()}`);
    }
    return keys;
  }
  /** Each proposal's keys ([key, label]) as of its revision, read once. */
  const keyCache = new Map();
  function keysOf(id, version, changesJson = null) {
    const kept = keyCache.get(id);
    if (kept?.version === version) return kept.keys;
    const changes = parse(changesJson ?? db.prepare('SELECT changes_json FROM ai_proposals WHERE id = ?').get(id)?.changes_json ?? 'null') ?? [];
    const keys = changes.flatMap(c => overlapKeys(c).map(k => [k, c.label || labelFor(c.sheet, c.values ?? {})]));
    keyCache.delete(id);
    keyCache.set(id, { version, keys });
    if (keyCache.size > 400) keyCache.delete(keyCache.keys().next().value);
    return keys;
  }
  /** The team's pending proposals by key (built again when one is added, revised or leaves pending). */
  let pendingIndex = null;
  function pendingKeys() {
    const rows = db
      .prepare("SELECT id, revision, updated_at FROM ai_proposals WHERE status = 'pending'")
      .all();
    const stamp = rows.map(r => `${r.id}:${r.revision}:${r.updated_at}`).join(',');
    if (pendingIndex?.stamp === stamp) return pendingIndex;
    const byKey = new Map();
    for (const r of rows)
      for (const [key] of keysOf(r.id, `${r.revision}:${r.updated_at}`)) {
        const ids = byKey.get(key) ?? new Set();
        ids.add(r.id);
        byKey.set(key, ids);
      }
    pendingIndex = { stamp, byKey };
    return pendingIndex;
  }
  /**
   * How much of a proposal's rows still to write the sheet holds now: { cells, inSheet }, the
   * cells and those holding the proposed value already. A new row whose pre-made row (its Insectary
   * ID) was typed into meanwhile is compared with that row.
   */
  function inSheetOf(changes) {
    const writing = changes.filter(c => !c.context && !c.applied && !c.placeholder && Object.keys(c.values ?? {}).length);
    const taken = takenRows(store, writing);
    let cells = 0;
    let inSheet = 0;
    for (const c of writing) {
      const held = c.create && c.values?.Insectary_ID ? taken.get(String(c.values.Insectary_ID)) : null;
      const record = c.create ? (held ? store.getRecord(held.recordId) : null) : currentRecord(store, c);
      for (const [field, value] of Object.entries(c.values)) {
        cells++;
        // A value typed over a formula, by the value the cell shows.
        const replacing = !!record?.formulas?.[field] && !!c.replaceFormula?.includes(field);
        if (record && !record.missing && cellHolds(c.sheet, field, value ?? null, record, replacing)) inSheet++;
      }
    }
    return { cells, inSheet };
  }

  /**
   * The team's other pending proposals that hold rows of `changes` (not those in `exclude`): who
   * drafted each, the rows of `changes` it holds too (their labels) and, unless `inSheet` is false,
   * how many of its cells the sheet holds already (`cells`, `alreadyInSheet`): a proposal drafted
   * before the rows were typed by hand holds them all.
   */
  function overlapsWith(changes, exclude = [], keys = null, { inSheet = true } = {}) {
    const { byKey } = pendingKeys();
    const skip = new Set(exclude.filter(Boolean));
    const found = new Map();
    for (const [key, label] of keys ?? changes.flatMap(c => overlapKeys(c).map(k => [k, c.label || labelFor(c.sheet, c.values ?? {})])))
      for (const id of byKey.get(key) ?? []) {
        if (skip.has(id)) continue;
        if (!found.has(id)) found.set(id, new Set());
        found.get(id).add(String(label));
      }
    if (!found.size) return [];
    const people = new Map();
    return [...found].map(([id, labels]) => {
      const p = db.prepare(`SELECT owner_id, reason${inSheet ? ', changes_json' : ''} FROM ai_proposals WHERE id = ?`).get(id);
      if (!people.has(p.owner_id)) {
        let name = null;
        try {
          name = db.prepare('SELECT display_name FROM users WHERE id = ?').get(p.owner_id)?.display_name;
        } catch {
          /* No users table (tests of the assistant alone). */
        }
        people.set(p.owner_id, name || p.owner_id);
      }
      const held = inSheet ? inSheetOf(parse(p.changes_json) ?? []) : null;
      return {
        proposalId: id,
        by: people.get(p.owner_id),
        reason: p.reason,
        rows: [...labels].slice(0, 10),
        count: labels.size,
        ...(held ? { cells: held.cells, alreadyInSheet: held.inSheet } : {}),
      };
    });
  }
  /** The notebook a page's proposal was read from (match_notebook), or null for another proposal. */
  function notebookOf(p) {
    const page = parse(p.page_json ?? 'null');
    if (KINDS[page?.kind]) return page.kind;
    const label = /^Cuaderno (.+?) \(/.exec(p.reason ?? '')?.[1];
    return kindByLabel(label);
  }
  /**
   * A pending proposal that overlaps a notebook page just matched (match_notebook's `overlaps`):
   * how many of the cells it would write the sheet already has (`alreadyInSheet` of `cells`), and
   * whether it is `superseded`: a page of the same notebook applied after it was drafted has
   * every row it would write among its lines (the page read again, maybe in another chat, and that
   * copy reviewed and applied; `rowsWritten`: how many of them it wrote, the rest the person left
   * as they were). Then it is discarded (`closed`) when it is the caller's, nobody worked on it in
   * the table and none of its rows is written; otherwise said, with why not.
   */
  function overlapState(found, user) {
    const p = db.prepare('SELECT * FROM ai_proposals WHERE id = ?').get(found.proposalId);
    if (!p || p.status !== 'pending' || isTable(p) || isSync(p)) return found;
    const changes = parse(p.changes_json) ?? [];
    const writing = changes.filter(c => !c.context && !c.applied && Object.keys(c.values ?? {}).length);
    // overlapsWith counts them already (inSheetOf).
    const held = 'alreadyInSheet' in found ? null : inSheetOf(changes);
    const out = held ? { ...found, cells: held.cells, alreadyInSheet: held.inSheet } : found;
    const kind = notebookOf(p);
    if (!kind || !writing.length) return out;
    // A row by its record, or by its sheet and label (a new row; a record a sync replaced).
    const keysOf = c => [...(c.create ? [] : [`row\u0000${c.recordId}`]), `${c.sheet}\u0000${c.label ?? ''}`];
    const later = db
      .prepare(
        "SELECT id, reason, page_json, changes_json, applied_json, applied_at FROM ai_proposals WHERE status = 'applied' AND applied_at > ? AND id != ? AND page_json IS NOT NULL ORDER BY applied_at DESC LIMIT 40",
      )
      .all(p.created_at, p.id);
    // The applied page's lines: its rows written, those the person left with nothing to write, its context rows.
    let rowsWritten = 0;
    const by = later.find(b => {
      if (notebookOf(b) !== kind) return false;
      const theirs = parse(b.changes_json) ?? [];
      const page = parse(b.page_json ?? 'null');
      const lines = new Set([
        ...theirs.flatMap(keysOf),
        ...(page?.lines ?? []).flatMap(l => [...(l.recordId ? [`row\u0000${l.recordId}`] : []), `${page.sheet}\u0000${l.id ?? ''}`]),
      ]);
      if (!writing.every(c => keysOf(c).some(k => lines.has(k)))) return false;
      const indexes = new Set([...(parse(b.applied_json ?? 'null') ?? []), ...theirs.flatMap((c, i) => (c.applied ? [i] : []))]);
      const written = new Set([...indexes].flatMap(i => (theirs[i] && !theirs[i].context ? keysOf(theirs[i]) : [])));
      rowsWritten = writing.filter(c => keysOf(c).some(k => written.has(k))).length;
      return true;
    });
    if (!by) return out;
    const superseded = { by: by.id, reason: by.reason, appliedAt: by.applied_at, rowsWritten };
    const why = !EDITORS.includes(user.role)
      ? 'this person cannot change proposals'
      : p.owner_id !== owner(user)
        ? `${personName(p.owner_id)}'s proposal: they discard it`
        : p.last_by === 'person' || changes.some(c => Object.keys(c.personEdits ?? {}).length || Object.values(c.doubts ?? {}).some(d => d?.checked))
          ? 'the person worked on it in the table'
          : changes.some(c => c.applied)
            ? 'some of its rows are written'
            : null;
    if (!why && discardProposal(p, 'ai')) return { ...out, superseded: { ...superseded, closed: true } };
    return { ...out, superseded: { ...superseded, closed: false, ...(why ? { why } : {}) } };
  }
  /** The columns the app's account cannot write, as last noted (server/premade.mjs noteProtection): changes the tables. */
  const protectionStamp = () => {
    try {
      return db.prepare("SELECT group_concat(value, '|') v FROM settings WHERE key LIKE 'protected:%'").get()?.v ?? '';
    } catch {
      return ''; // No settings table (tests of the assistant alone).
    }
  };
  /** A stored pending proposal's overlaps (its keys read once per revision). */
  const overlapsOfRow = r => overlapsWith([], [r.id], keysOf(r.id, `${r.revision}:${r.updated_at}`, r.changes_json), { inSheet: false });

  /** A drafted proposal saved for review: it shows at once in Cambios propuestos (and the chat). */
  function saveProposal(changes, reason, context, issueIds = [], view = null, photos = [], page = null, by = 'ai') {
    const id = randomUUID();
    const time = now();
    const chat = context.t3 ? chatOfCall(context) : null;
    db.prepare(
      'INSERT INTO ai_proposals (id,thread_id,owner_id,changes_json,reason,status,created_at,issues_json,updated_at,last_by,t3_thread,t3_title,t3_tool_use,view_json,page_json) VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)',
    ).run(
      id,
      context.threadId,
      owner(context.user),
      json(changes),
      clip(reason, 500),
      'pending',
      time,
      issueIds.length ? json(issueIds) : null,
      time,
      by,
      chat?.id ?? null,
      chat?.title ?? null,
      context.t3?.toolUseId ?? null,
      view ? json(view) : null,
      photos.length || page ? json({ ...(photos.length ? { photos } : {}), ...page }) : null,
    );
    const proposal = { id, changes, reason: clip(reason, 500), status: 'pending' };
    context.proposals.push(proposal);
    changed(owner(context.user));
    return { ...proposal, chat: chat?.id ?? null };
  }

  /** The app's address of a page (`#/…`): absolute with the app's public address. */
  const appUrl = hash => {
    const base = String(config.publicUrl || '').replace(/\/+$/, '');
    return `${base ? `${base}/` : ''}#/${hash}`;
  };
  /**
   * The links of a proposal: `link`, a page with that proposal alone (#/propuestas/<id>, any
   * device, no T3 needed); `assistantLink`, the Asistente tab with it beside its T3 chat
   * (AssistantView reads propuesta/chat; without chat it finds the chat).
   */
  function proposalLink(id, chat = null) {
    const q = new URLSearchParams({ propuesta: id });
    if (chat) q.set('chat', chat);
    return { link: appUrl(`propuestas/${encodeURIComponent(id)}`), assistantLink: appUrl(`asistente?${q}`) };
  }
  /** The page with every proposal of a T3 chat (#/propuestas?chat=<thread>). */
  const chatProposalsLink = chat => appUrl(`propuestas?${new URLSearchParams({ chat })}`);
  /** The chat a proposal is shown with: its T3 chat, else the chat of this call when T3 knows it. */
  const chatOf = (proposal, context) => proposal?.t3_thread || (context?.t3 ? (chatOfCall(context)?.id ?? null) : null);

  const initialsCache = new Map();
  const initialsOf = user => {
    const key = owner(user) || user?.username || '';
    const hit = initialsCache.get(key);
    if (hit && hit.until > Date.now()) return hit.value;
    const value = initialsFor(user);
    initialsCache.set(key, { value, until: Date.now() + 600000 });
    return value;
  };

  /**
   * A note the assistant writes, in the team's form: "d/m/yy INI: text" after
   * what the cell already holds (" | " between them), never over it. Text that
   * already starts with the old note (the assistant kept it) only gets its new
   * part prefixed; a note already dated keeps its own prefix.
   */
  function addedNote(before, text, user) {
    const note = String(text).trim();
    const dated = s => (NOTE_PREFIX.test(s) ? s : noteText(s, { today: ecuadorDay(), initials: initialsOf(user) }));
    if (isNone(before)) return dated(note);
    const old = String(before).trim();
    if (note === old) return old;
    if (note.startsWith(old)) {
      const tail = note.slice(old.length).replace(/^\s*\|\s*/, '').trim();
      return tail ? `${old} | ${dated(tail)}` : old;
    }
    return `${old} | ${dated(note)}`;
  }

  /**
   * The values the assistant gave for one row, as a proposal keeps them. null,
   * "" or a missing value is no change (listed in `ignored`, or DROP with
   * keepDrops, for update_proposal to take back a change it proposed);
   * { clear: true } empties an existing row's cell (null, the only way to);
   * { replace: text } is taken as it is; a note is added after the existing one.
   */
  function fromAssistant(record, raw, user, { keepDrops = false } = {}) {
    if (!raw || typeof raw !== 'object' || Array.isArray(raw)) return { values: raw, ignored: [] };
    const values = {},
      ignored = [];
    const nothing = field => (keepDrops ? (values[field] = DROP) : ignored.push(field));
    for (const [field, value] of Object.entries(raw)) {
      const object = value && typeof value === 'object' && !Array.isArray(value);
      if (value === null || value === undefined || value === '') nothing(field);
      else if (object && (value.clear === true || ('replace' in value && isNone(value.replace) && value.replace !== 'NA'))) {
        if (record) values[field] = null;
        else if (keepDrops) values[field] = DROP;
      } else if (object && 'replace' in value) values[field] = value.replace;
      else if (NOTE_FIELD.test(field) && typeof value === 'string') values[field] = addedNote(record?.values?.[field], value, user);
      else values[field] = value;
    }
    return { values, ignored };
  }

  /** Values with each column named as the sheet names it ("sex" → Sex, "pupa date" → PUPA DATE): { values } or { error }. */
  function sheetNames(sheet, values, at) {
    if (!moduleMap.has(sheet)) return { values };
    const out = withColumnNames(sheet, values);
    return out.error ? { error: `${at}: ${out.error}` } : out;
  }

  /**
   * Rows the assistant names by what the sheet shows ({sheet, id: "W2B"}, a bare ID, {sheet, key})
   * with their app recordId: { changes } or { error } saying which row and what to give instead.
   */
  function withRecordIds(list, what = 'changes') {
    const changes = Array.isArray(list) ? list : [];
    if (!changes.length) return { changes };
    const refs = changes.map(c =>
      c && typeof c === 'object' && c.recordId === undefined && (c.id !== undefined || c.key !== undefined)
        ? { sheet: c.sheet, id: c.id, key: c.key }
        : { recordId: c?.recordId, sheet: c?.sheet },
    );
    const { ids, problems } = resolveRows(store, refs);
    if (problems.length) return { error: problems.slice(0, 5).map(p => `${what}[${p.index}]: ${p.error}`).join(' ') };
    return {
      changes: changes.map((c, i) => {
        const named = { ...c, recordId: ids[i] };
        delete named.id;
        delete named.key;
        return named;
      }),
    };
  }

  /** propose_changes' arguments with the assistant's values read as fromAssistant says (and the columns as the sheet names them). */
  function assistantArgs(args, user) {
    const ignored = [];
    const changes = [];
    for (const [i, change] of (Array.isArray(args.changes) ? args.changes : []).entries()) {
      const record = store.getRecord(String(change?.recordId ?? ''));
      const live = record && !record.missing ? record : null;
      const given = live ? sheetNames(live.sheet, change?.values, `changes[${i}] (${live.label})`) : { values: change?.values };
      if (given.error) return given;
      const out = fromAssistant(live, given.values, user);
      ignored.push(...out.ignored.map(field => `${record?.label ?? clip(change?.recordId, 60)}: ${field}`));
      // Only nulls: nothing to change in that row.
      if (out.ignored.length && out.values && !Object.keys(out.values).length) continue;
      changes.push({ ...change, values: out.values });
    }
    const newRows = [];
    for (const [i, row] of (Array.isArray(args.newRows) ? args.newRows : []).entries()) {
      const given = sheetNames(String(row?.sheet ?? ''), row?.values, `newRows[${i}]`);
      if (given.error) return given;
      newRows.push({ ...row, values: fromAssistant(null, given.values, user).values });
    }
    return { args: { ...args, changes, newRows }, ignored };
  }

  /**
   * propose_changes' `bulk`: the same values for many existing rows, each group
   * picking the rows of one sheet by recordIds and/or filters (records-tool
   * pickRows), turned into ordinary changes ({ recordId, values, note }) after
   * the rows listed in `changes`. A row already listed (or in an earlier group)
   * takes only the columns it does not give yet. The values are checked once per
   * group (columns, strict lists) before the rows are drafted one by one.
   * Returns { changes, groups: [{ sheet, ids, matched, missing }] } or { error }.
   */
  function bulkChanges(input) {
    const groups = Array.isArray(input.bulk) ? input.bulk : [input.bulk];
    if (groups.length > 10) return { error: 'bulk takes up to 10 groups' };
    const listed = Array.isArray(input.changes) ? input.changes : [];
    const newRows = Array.isArray(input.newRows) ? input.newRows : [];
    if (listed.length + newRows.length > PROPOSAL_ROWS) return { error: tooManyRows(listed.length + newRows.length) };
    const changes = listed.map(c => ({ ...c }));
    const byId = new Map(changes.map(c => [String(c?.recordId ?? ''), c]));
    const out = [];
    let picked = 0;
    for (const [i, group] of groups.entries()) {
      const at = `bulk[${i}]`;
      if (!group || typeof group !== 'object' || Array.isArray(group)) return { error: `${at}: give sheet, filters and/or recordIds, and set` };
      if (group.set && typeof group.set === 'object' && !Array.isArray(group.set) && !Object.keys(group.set).length)
        return { error: `${at}: empty set. Give at least one intended column → value or omit this group if no edit was intended. No proposal created.` };
      if (!group.set || typeof group.set !== 'object' || Array.isArray(group.set) || Object.keys(group.set).length > 80)
        return { error: `${at}: set must be column → value` };
      if (Object.values(group.set).every(v => v === null || v === undefined || v === ''))
        return { error: `${at}: every value in set is null or empty, and null means no change. To empty a cell give {"clear": true}. No proposal created.` };
      const rows = groupRows(group);
      if (rows.error) return { error: `${at}: ${rows.error}` };
      const named = sheetNames(rows.mod.id, group.set, `${at}: set`);
      if (named.error) return named;
      const set = named.values;
      // A formula bulk: only the rows whose cell holds a formula (onlyWhereFormula), or this one (replacesFormula).
      const formulaFields = Object.keys(set).filter(f => isFormulaValue(set[f]) && !isSumField(rows.mod.id, f));
      if ((group.onlyWhereFormula || group.replacesFormula !== undefined) && !formulaFields.length)
        return { error: `${at}: onlyWhereFormula and replacesFormula go with a {"formula": "=..."} in set` };
      if (group.replacesFormula !== undefined && typeof group.replacesFormula !== 'string')
        return { error: `${at}: replacesFormula is the old formula's text, with {row} for the row's number` };
      if (formulaFields.length) {
        // Checked once, on the first row, before the rows are drafted one by one.
        const first = rows.rows[0]?.record ?? (rows.rows[0] && store.getRecord(rows.rows[0].id));
        for (const f of formulaFields) {
          const checked = checkFormula(rows.mod.id, set[f], first?.row ?? 2, store.layouts?.get(rows.mod.id));
          if (checked.error) return { error: `${at}: set.${f}: ${checked.error}` };
        }
        if (group.onlyWhereFormula || group.replacesFormula !== undefined) {
          rows.rows = rows.rows.filter(r => {
            const formulas = store.getRecord(r.id)?.formulas ?? {};
            const row = store.getRecord(r.id)?.row;
            return formulaFields.every(f =>
              group.replacesFormula !== undefined ? !!formulas[f] && sameFormula(formulas[f], withRow(group.replacesFormula, row)) : !!formulas[f],
            );
          });
        }
      }
      const unwritten = Object.keys(set).find(f => isNotWritten(rows.mod.id, f));
      if (unwritten) return { error: `${at}: ${notWrittenWhy(rows.mod.id, unwritten)}` };
      picked += rows.rows.length;
      if (picked > BULK_PICKED) return { error: `${at}: ${picked} rows picked. ${narrower()}` };
      // The values as the sheet will take them ({"clear": true} empties, a note is text), checked once.
      const plain = Object.fromEntries(
        Object.entries(set)
          .filter(([f]) => !formulaFields.includes(f))
          .map(([f, v]) => [f, v && typeof v === 'object' && !Array.isArray(v) ? ('replace' in v ? v.replace : null) : v]),
      );
      try {
        validateValues(rows.mod.id, withSheetTimes(plain));
      } catch (e) {
        return { error: `${at}: ${e.message}` };
      }
      const lists = listOptions(store, rows.mod.id);
      for (const [field, value] of Object.entries(plain)) {
        const problem = lists[field]?.strict && listProblem(lists, field, value);
        if (problem) return { error: `${at}: ${problem}` };
      }
      for (const row of rows.rows) {
        const known = byId.get(row.id);
        if (known) {
          known.values = { ...set, ...(known.values && typeof known.values === 'object' ? known.values : {}) };
          known.note ||= group.note;
          continue;
        }
        const change = { recordId: row.id, values: set, note: group.note };
        changes.push(change);
        byId.set(row.id, change);
      }
      out.push({ sheet: rows.mod.id, ids: new Set(rows.rows.map(r => r.id)), matched: rows.rows.length, missing: rows.missing });
    }
    return { changes, groups: out };
  }

  /**
   * A bulk group's rows: pickRows (recordIds and/or filters, the rows in use), or `rows: { from, to }`,
   * the sheet's rows in that range, the empty pre-made ones too (filters, if given, apply to them).
   */
  function groupRows(group) {
    if (group.rows === undefined) return pickRows(store, group);
    const from = Number(group.rows?.from),
      to = Number(group.rows?.to);
    const mod = moduleMap.get(String(group.sheet ?? ''));
    if (!mod) return { error: `Unknown sheet ${clip(group.sheet, 60)}` };
    if (!Number.isInteger(from) || !Number.isInteger(to) || from <= mod.headerRow || to < from)
      return { error: `rows: give { from, to }, sheet row numbers below the header (row ${mod.headerRow})` };
    if (to - from + 1 > BULK_PICKED) return { error: `rows: at most ${BULK_PICKED} rows (${from}–${to} is ${to - from + 1}). ${narrower()}` };
    const ids = db
      .prepare('SELECT id FROM records WHERE sheet = ? AND missing = 0 AND row_num BETWEEN ? AND ? ORDER BY row_num')
      .all(mod.id, from, to)
      .map(r => r.id);
    if (group.recordIds !== undefined) return { error: 'rows: give rows or recordIds, not both' };
    if (!ids.length) return { mod, rows: [], missing: [] };
    const filters = group.filters && typeof group.filters === 'object' && Object.keys(group.filters).length ? group.filters : null;
    if (!filters) return { mod, rows: ids.map(id => ({ id })), missing: [] };
    return pickRows(store, { sheet: mod.id, recordIds: ids, filters });
  }

  /**
   * What a bulk call picked, per group: the rows matched, those left out because they
   * already hold the values, ids not in the sheet, and a few rows as they will change.
   */
  function bulkSummary(groups, changes) {
    const readable = (sheet, values) =>
      Object.fromEntries(
        Object.entries(values ?? {}).map(([f, v]) => [
          f,
          moduleMap.get(sheet)?.fields.find(x => x.key === f)?.type === 'date' && typeof v === 'number' ? isoDate(v) : v,
        ]),
      );
    return groups.map(g => {
      const mine = changes.filter(c => g.ids.has(c.recordId));
      return {
        sheet: g.sheet,
        matched: g.matched,
        changed: mine.length,
        ...(g.matched > mine.length ? { alreadySet: g.matched - mine.length } : {}),
        ...(g.missing.length ? { notInSheet: g.missing.slice(0, 20) } : {}),
        preview: mine.slice(0, 5).map(c => ({ row: c.row, label: c.label, before: readable(c.sheet, c.before), after: readable(c.sheet, c.values) })),
      };
    });
  }

  /** What to tell about the formulas a row of a proposal writes (formula-patterns.mjs formulaNotes), by column. */
  function formulaNotesOf(change) {
    if (!change.formulaCells?.length || change.create || !change.row) return {};
    const values = { ...(store.getRecord(change.recordId)?.values ?? {}), ...change.values };
    const out = {};
    for (const field of change.formulaCells) {
      const notes = formulaNotes(store, change.sheet, field, change.values[field], change.row, values);
      if (notes.length) out[field] = notes;
    }
    return out;
  }
  /** The formula notes of a proposal's rows, for the assistant: one line per column and kind of note, with how many rows. */
  function formulaNotesSummary(changes) {
    const seen = new Map();
    for (const change of changes)
      for (const [field, notes] of Object.entries(formulaNotesOf(change)))
        for (const note of notes) {
          const key = `${change.sheet}\u0000${field}\u0000${note.code}`;
          const entry = seen.get(key) ?? seen.set(key, { sheet: change.sheet, column: field, rows: 0, note: formulaNoteText(note, change.row) }).get(key);
          entry.rows++;
        }
    return [...seen.values()];
  }

  /**
   * propose_changes' missingFormulas: the cells «Fórmulas que faltan» lists for
   * each group (sheet · column · kind) become changes writing the column's
   * formula, added to `changes`; at most FORMULA_ROWS rows (`left`: how many wait
   * for another proposal, once this one is applied).
   */
  async function missingFormulaChanges(input) {
    const wanted = input.missingFormulas;
    if (!Array.isArray(wanted) || !wanted.length || wanted.length > 20)
      return { error: 'missingFormulas: 1 to 20 groups, each {sheet, column, kind?}' };
    const { items } = await allSuggestions(store);
    const listed = items.filter(s => s.source === 'formulas');
    const byRow = new Map();
    let left = 0;
    for (const [i, w] of wanted.entries()) {
      const at = `missingFormulas[${i}]`;
      const column = columnOf(String(w?.sheet ?? ''), w?.column);
      if (column.error) return { error: `${at}: ${column.error}` };
      const sheet = String(w.sheet);
      const group = formulaGroup(sheet, column.key, w.kind ? clip(w.kind, 80) : null);
      const certainties = w.certainty ? String(w.certainty).split(',').map(c => c.trim()) : ['certain', 'likely'];
      const bad = certainties.find(c => !CERTAINTIES.includes(c));
      if (bad) return { error: `${at}: certainty is ${CERTAINTIES.join(', ')}` };
      const found = listed.filter(s => s.group === group && certainties.includes(s.certainty));
      if (!found.length) {
        const groups = [...new Set(listed.filter(s => s.sheet === sheet).map(s => s.group))];
        return { error: `${at}: no missing formulas in ${group} (${certainties.join(', ')}). ${groups.length ? `Groups of ${sheet}: ${groups.join('; ')}` : `None listed in ${sheet}.`}` };
      }
      for (const s of found) {
        const row = byRow.get(s.recordId);
        if (!row && byRow.size >= FORMULA_ROWS) {
          left++;
          continue;
        }
        if (row) row.values[s.field] = { formula: s.suggested };
        else byRow.set(s.recordId, { recordId: s.recordId, values: { [s.field]: { formula: s.suggested } }, note: clip(s.reason, 300) });
      }
    }
    return { args: { ...input, missingFormulas: undefined, changes: [...(input.changes ?? []), ...byRow.values()] }, left };
  }

  /**
   * propose_changes as the assistant calls it; `literal` for fixes built by the
   * app (the Revisión tab), whose values are taken as they are; `found`: the
   * checks' scan the caller holds (freshIssues), for the rows' lookAt; `known`: the newest one there
   * is (latestIssues), so that drafting never waits for a scan of the whole workbook.
   */
  function proposeChanges(input, context, { literal = false, found = null, known = null, decorate = null } = {}) {
    if (!EDITORS.includes(context.user.role)) return { error: 'Your role cannot propose edits' };
    if (!literal && Array.isArray(input.changes) && input.changes.length) {
      const named = withRecordIds(input.changes);
      if (named.error) return named;
      input = { ...input, changes: named.changes };
    }
    const bulk = !literal && input.bulk !== undefined && input.bulk !== null ? bulkChanges(input) : null;
    if (bulk?.error) return bulk;
    const given = bulk ? { ...input, changes: bulk.changes } : input;
    const read = literal ? { args: given, ignored: [] } : assistantArgs(given, context.user);
    if (read.error) return read;
    const { args, ignored } = read;
    if (ignored.length && !args.changes.length && !args.newRows.length)
      return { error: 'Every value was null, and null means no change. To empty a cell give {"clear": true}. No proposal created.' };
    const isEmpty = v => v && typeof v === 'object' && !Array.isArray(v) && !Object.keys(v).length;
    const blank = (args.changes ?? []).map(c => isEmpty(c?.values) && store.getRecord(String(c.recordId ?? ''))).find(Boolean);
    if (blank) return { error: `${blank.label}: empty values. Give at least one intended column → value or omit this row. No proposal created.` };
    // A bulk call's rows are counted once those already holding its values are left out.
    const drafted = draftChanges(args, idsFor(), bulk ? Infinity : PROPOSAL_ROWS, { guards: !literal });
    if (drafted.error) return drafted;
    const { changes } = drafted;
    // What the app read with the rows (a walk's notes and photos): hints, doubts, cells to type.
    decorate?.(changes);
    // Identifiers changed on many rows: doubtful, each against a photo or its envelope.
    const idChanges = literal ? {} : guardIdChanges(changes);
    if (changes.length > rowCap(changes))
      return {
        error: `${changes.length} rows to change. ${rowCap(changes) > PROPOSAL_ROWS ? `A proposal that only writes formulas takes at most ${FORMULA_ROWS} rows: split the rows (bulk rows: { from, to }).` : narrower()}`,
      };
    const viewLeftOut = [];
    const view = readView(input.view, [...new Set(changes.map(c => c.sheet))], null, viewLeftOut);
    if (view?.error) return view;
    // The photos the values were read from (T3 attachments), shown beside the table as a notebook page's.
    const shot = input.photo !== undefined && input.photo !== null && input.photo !== '' ? photosOf(config.t3?.home, input) : null;
    if (shot && !shot.photos.length) return { error: 'No photo by that name', photoNote: PHOTO_NOTE };
    const issueIds = Array.isArray(args.issueIds) ? args.issueIds.slice(0, 500).map(i => clip(i, 200)) : [];
    const saved = saveProposal(changes, args.reason, context, issueIds, view, shot?.photos ?? []);
    // The same rows (or the same new clutches, butterflies) in a pending proposal of anyone on the team.
    const overlaps = overlapsWith(changes, [saved.id]);
    const dropped = [...new Set(changes.flatMap(c => c.dropped ?? []))];
    const noSample = changes.flatMap((c, index) => {
      const warned = proposalSampleWarnings(c, c.create ? null : store.getRecord(c.recordId));
      return warned ? [{ index, label: c.label, missing: Object.keys(warned) }] : [];
    });
    // What the rows hold that the person should hear about (the preview shows few of them).
    const look = lookAt(store, changes, {
      told: noSample.flatMap(n => n.missing.map(field => ({ index: n.index, field }))),
      formulaEmpty: speciesLeftEmpty(changes),
      found,
      known,
    });
    // Formulas not the column's usual one, or looking up whole columns: said with how many rows.
    // (A SPECIES set back to its column's formula, speciesFromClutch, is the sheet's own formula: not told.)
    const written = changes.map(c => (c.doubts?.SPECIES?.guard ? { ...c, formulaCells: c.formulaCells?.filter(f => f !== 'SPECIES') } : c));
    const formulaNoted = formulaNotesSummary(written);
    // What the formulas cost the workbook's recalculation (server/formula-cost.mjs).
    const formulaCost = formulaCostAnswer(proposalFormulaCost(store, written));
    // Row indexes for update_proposal (new rows first, then edits of existing rows). A long
    // proposal: a bulk call's preview, or where to read them.
    const listed = changes.length <= (bulk ? 30 : 100);
    return {
      proposalId: saved.id,
      ...proposalLink(saved.id, saved.chat),
      rows: changes.length,
      status: 'waiting for the person to confirm',
      ...(shot ? { photos: shot.photos.length, ...(shot.refused.length ? { photoNotShown: shot.refused, photoNote: PHOTO_NOTE } : {}) } : {}),
      ...(bulk ? { bulk: bulkSummary(bulk.groups, changes) } : {}),
      ...(noSample.length
        ? {
            preservedWithoutSample: noSample,
            preservedWithoutSampleNote:
              'These rows leave a preserved butterfly without its CAM_ID or Tube_1_id; the table marks those cells. Ask the person for them.',
          }
        : {}),
      ...(look ? { lookAt: look } : {}),
      ...(overlaps.length ? { overlaps } : {}),
      ...idChanges,
      ...speciesAnswer(changes),
      ...(formulaNoted.length ? { formulaNotes: formulaNoted } : {}),
      ...(formulaCost ? { formulaCost } : {}),
      ...formulaAnswer(changes, dropped),
      ...(ignored.length ? { noChange: ignored.slice(0, 50), noChangeNote: 'null means no change: these cells keep the sheet value. To empty one give {"clear": true}.' } : {}),
      ...(viewLeftOut.length ? { viewLeftOut, viewLeftOutNote: VIEW_LEFT_OUT_NOTE } : {}),
      ...(listed
        ? { table: changes.map((c, index) => ({ index, sheet: c.sheet, label: c.label, ...(c.create ? { create: true } : { row: c.row }) })) }
        : bulk
          ? {}
          : { table: 'get_proposal with full: true lists every row with its index' }),
    };
  }

  // ------------------------------------------------------------ proposals revised in place
  /*
   * A pending proposal changes while the person reviews it: the assistant
   * revises it (update_proposal, a notebook page matched again) and the person
   * corrects cells in the table (POST …/edit). Each row keeps its key (the
   * clientId of a new row, the recordId of an edited one) and the cells the
   * person typed: personEdits = field → { ai: what the assistant had proposed
   * (absent: no change to that cell), by, at }. The assistant does not
   * overwrite those unless asked; it gets them back as conflicts. A cell the
   * person set back to the sheet's value (or emptied, in a new row) keeps its
   * mark with the assistant's value and is left out of `values`: the table shows
   * the suggestion aside, and applying writes only `values` (a row left without
   * any is not written).
   */
  // `key`: kept by a row whose record a sync replaced (withCurrentRecord), so the table finds it as before.
  const rowKey = change => change.key ?? change.clientId ?? change.recordId;
  const proposedOf = (change, field) => (field in change.values ? change.values[field] : undefined);
  const same = (a, b) => comparable(a) === comparable(b);
  /** A value as the save will store it (dates as serials, times as day fractions), to compare it. */
  function normal(sheet, field, value) {
    try {
      const out = validateValues(sheet, withSheetTimes({ [field]: value }))[field];
      return out?.formula ?? out;
    } catch {
      return value;
    }
  }

  /** A cell of a row set (not yet checked). In an existing row, the sheet's own value means no change there. */
  function setCell(change, field, value) {
    const values = { ...change.values };
    // A cell written as a formula: {"formula"} given, or its text edited still starting with "=".
    const formula = isFormulaValue(value) || (typeof value === 'string' && value.trim().startsWith('=') && !!change.formulaCells?.includes(field));
    const cells = (change.formulaCells ?? []).filter(f => f !== field);
    if (formula) {
      values[field] = withRow(isFormulaValue(value) ? value.formula : value, change.row).trim();
      return { ...change, values, formulaCells: [...cells, field] };
    }
    change = { ...change };
    if (cells.length) change.formulaCells = cells;
    else delete change.formulaCells;
    // The assistant dropped its change: the cell goes back to the sheet's value (or empty, in a new row).
    if (value === DROP) {
      delete values[field];
      return { ...change, values };
    }
    if (!change.create && !isSumField(change.sheet, field)) {
      const record = store.getRecord(change.recordId);
      if (same(normal(change.sheet, field, value), record?.values?.[field] ?? null)) {
        delete values[field];
        return { ...change, values };
      }
    }
    if (value === null && change.create) delete values[field];
    else values[field] = value;
    return { ...change, values };
  }

  /**
   * A row's marks on its formula cells (formulaMarks) as the row checked again gives them: the
   * others' (a notebook's doubts and hints) kept, a formula doubt already checked kept checked
   * while its value is the same.
   */
  function remarked(change, next) {
    const others = map => Object.entries(map ?? {}).filter(([, m]) => !m?.formula && !m?.guard);
    // A guard's doubt (speciesFromClutch, ID changes) stays while its cell keeps the value it was about.
    const guarded = Object.entries(change.doubts ?? {}).filter(
      ([f, m]) => m?.guard && !(f in (next.doubts ?? {})) && f in (next.values ?? {}) && same(change.values?.[f], next.values[f]),
    );
    const doubts = Object.fromEntries([
      ...others(change.doubts),
      ...guarded,
      ...Object.entries(next.doubts ?? {}).map(([f, d]) => {
        const was = change.doubts?.[f];
        return [f, (was?.formula || was?.guard) && was.checked && same(change.values?.[f], next.values?.[f]) ? { ...d, checked: was.checked } : d];
      }),
    ]);
    const hints = Object.fromEntries([...others(change.hints), ...Object.entries(next.hints ?? {})]);
    return {
      doubts: Object.keys(doubts).length ? doubts : undefined,
      hints: Object.keys(hints).length ? hints : undefined,
      formulaLeft: next.formulaLeft,
    };
  }

  /**
   * One row checked again as propose_changes checks it: { change, dropped } or { error }.
   * An existing row keeps what the sheet had when each cell was read (`before`): only
   * `fresh`, the cell the assistant sets now, is read again, so a cell edited in the
   * sheet meanwhile stays told apart (server/sheet-edits.mjs).
   */
  function redraftRow(change, index, others, used, fresh = null) {
    const personEdits = change.personEdits && Object.keys(change.personEdits).length ? change.personEdits : undefined;
    const keep = next => ({ ...change, ...next, personEdits, ...remarked(change, next) });
    const read = drafted => {
      const out = { ...drafted };
      for (const [f, v] of Object.entries(change.before ?? {})) if (f !== fresh) out[f] = v;
      return out;
    };
    if (!Object.keys(change.values).length)
      return { change: keep(change.create ? { values: {} } : { values: {}, before: read({}), replaceFormula: [] }), dropped: [] };
    if (change.create) {
      const proposed = new Set(others.filter(c => c.create).flatMap(c => uniqueKeys(c.sheet, c.values).map(k => k[2])));
      const out = proposedRow({ sheet: change.sheet, values: change.values, note: change.note }, index, { proposed, used }, change.clientId);
      // Only formula columns: they are left out, as an empty row.
      if (/the new row has no values$/.test(out.error ?? ''))
        return { change: keep({ values: {} }), dropped: Object.keys(change.values) };
      if (out.error) return { error: out.error.replace(/^newRows\[\d+\]: /, '') };
      const { dropped = [], ...fresh } = out.change;
      // A row whose ID (and species) was set back or emptied keeps the name it was shown with, not "Insectary".
      const named =
        !!fresh.values.SPECIES || moduleMap.get(change.sheet).identityFields.some(key => isIdValue(fresh.values[key]));
      return { change: { ...keep(fresh), ...(named || !change.label ? {} : { label: change.label }), dropped: undefined }, dropped };
    }
    // Drafted on the row's record as the sheet has it now (one a sync replaced: the new one), under its key.
    const current = withCurrentRecord(change);
    // Its formula cells go back as formulas ({"formula"}), the rest as they are.
    const given = Object.fromEntries(
      Object.entries(change.values).map(([f, v]) => [f, change.formulaCells?.includes(f) ? { formula: v } : v]),
    );
    const out = draftChanges({ changes: [{ recordId: current.recordId, values: given, note: change.note }] });
    if (out.error === 'Every proposed value is already in the sheet')
      return { change: keep({ values: {}, before: read({}), replaceFormula: [], formulaCells: undefined }), dropped: [] };
    if (out.error) return { error: out.error };
    const key = current.key ? { key: current.key } : {};
    return { change: keep({ formulaCells: undefined, ...out.changes[0], ...key, before: read(out.changes[0].before) }), dropped: [] };
  }

  /**
   * Revises a proposal's rows. `by`: 'ai' or 'person'. ops: set [{ ref (index or
   * key), values, note, before }], remove [ref], add { changes, newRows } (the
   * assistant's new rows), addEmpty [{ sheet }] (an empty new row the person fills),
   * sheet [{ ref, field, use }] (the person's choice on a cell edited in the sheet:
   * 'sheet' or 'proposal'; a value they type there chooses the proposal's, theirs;
   * a value the assistant sets there is read again against the sheet).
   * Each cell is checked as it is set: a refused cell keeps its value (for the
   * assistant the caller refuses the whole revision).
   */
  function reviseChanges(changes, ops, { by, force = false, user } = {}) {
    let rows = changes.map(c => ({ ...c, values: { ...c.values }, ...(c.personEdits ? { personEdits: { ...c.personEdits } } : {}) }));
    // A row an apply of its sheet wrote already (the proposal applied one sheet at a time) stays as written: -2.
    const written = new Set();
    const find = ref => {
      const i = typeof ref === 'number' ? (rows[ref] ? ref : -1) : rows.findIndex(c => rowKey(c) === ref);
      if (i >= 0 && rows[i].applied) {
        written.add(i);
        return -2;
      }
      return i;
    };
    const out = { conflicts: [], rejected: [], overrode: [], leftOut: [] };
    let index;
    const used = () => (index ??= uniqueIdIndex(store));
    const where = i => ({ index: i, key: rowKey(rows[i]), label: rows[i].label, sheet: rows[i].sheet });
    const who = user ? clip(user.displayName || user.username || owner(user), 80) : 'person';

    for (const op of ops.set ?? []) {
      const i = find(op.ref);
      if (i < 0) {
        if (i === -1) out.rejected.push({ ref: op.ref, message: `Row ${clip(op.ref, 60)} is not in the proposal` });
        continue;
      }
      // The assistant's own note, with the one it replaced (a page matched again keeps it while the line reads the same).
      if (typeof op.note === 'string' && by === 'ai')
        rows[i] = { ...rows[i], note: clip(op.note, 300), aiNote: rows[i].aiNote ?? { read: rows[i].note ?? '' } };
      // The assistant's mark on the row (yellow, as in show_rows tables); false takes it off.
      if (typeof op.highlight === 'boolean' && by === 'ai') {
        const { highlight: _, ...rest } = rows[i];
        rows[i] = op.highlight ? { ...rest, highlight: true } : rest;
      }
      const values = op.values && typeof op.values === 'object' && !Array.isArray(op.values) ? op.values : {};
      for (const [field, raw] of Object.entries(values)) {
        const row = rows[i];
        const current = proposedOf(row, field);
        const mark = row.personEdits?.[field];
        // "Valor de la IA" where the assistant proposed nothing (or it is already there): nothing to do.
        if (raw === AI_VALUE && !(mark && 'ai' in mark)) continue;
        const value = raw === AI_VALUE ? mark.ai : raw === '' || raw === undefined ? null : raw;
        if (by === 'ai' && mark && !force) {
          if (value === DROP ? current !== undefined : !same(normal(row.sheet, field, value), current))
            out.conflicts.push({ ...where(i), field, person: current ?? null, yours: value === DROP ? 'no change' : value });
          continue;
        }
        const drafted = redraftRow(setCell(row, field, value), i, rows.filter((_, j) => j !== i), used, by === 'ai' ? field : null);
        // The species the new row's formula will give: left to the formula, nothing to say.
        const left = drafted.change?.formulaLeft?.find(l => l.field === field);
        const toFormula =
          !drafted.error &&
          row.create &&
          value !== DROP &&
          (left?.why === 'same' || sameAsFormula(formulaWillGive(row.sheet, field, drafted.change.values, null) ?? null, value));
        if (drafted.error || (drafted.dropped.includes(field) && !toFormula)) {
          const message =
            drafted.error ??
            (left?.why === 'protected'
              ? `${field} is protected in the sheet; the new row leaves it to the sheet`
              : `${field} is a formula in the new row; it is left empty`);
          if (drafted.error || by === 'person') out.rejected.push({ ...where(i), field, message });
          else out.leftOut.push(field);
          if (drafted.error) continue;
        }
        let next = drafted.change;
        const after = proposedOf(next, field);
        const marks = { ...next.personEdits };
        // The assistant wrote another value in a doubtful cell (the person told it): no longer a doubt.
        if (by === 'ai' && !same(after, current)) next = dropDoubt(next, field);
        // The person took the assistant's reading again with its button: they looked at it.
        if (by === 'person' && raw === AI_VALUE) next = setChecked(next, field, true, who, 'ai-value');
        // A cell edited in the sheet since it was read: what the person writes there goes over it.
        if (after === undefined || by === 'ai') next = forget(next, field);
        else if (!next.create) {
          const record = store.getRecord(next.recordId);
          next = editedInSheet(next, record, field) ? decide(next, record, field, 'proposal', who) : forget(next, field);
        }
        if (by === 'ai') delete marks[field];
        else {
          const ai = mark ? mark.ai : current;
          // What the person saw when they started typing was replaced by the assistant meanwhile.
          if (op.before && field in op.before && !same(op.before[field], current) && !same(current, after))
            out.overrode.push({ ...where(i), field, ai: current ?? null });
          // Back to what the assistant proposed (or, where it proposed nothing, to no change): no longer theirs.
          // A cell set back to the sheet keeps the assistant's value aside, even one that emptied it (null).
          const back = after === undefined || ai === undefined ? after === ai : same(after, ai);
          if (back) delete marks[field];
          else marks[field] = { ...(ai === undefined ? {} : { ai }), by: who, at: now() };
        }
        rows[i] = { ...next, personEdits: Object.keys(marks).length ? marks : undefined };
        // The assistant's own edit, with what the row held before it (`read`; none: no change there), so a
        // page matched again keeps it while the new reading of that cell is the same (carryEdits).
        if (by === 'ai') {
          const had = row.aiEdits?.[field];
          const read = had ? had.read : current;
          const edits = { ...rows[i].aiEdits };
          const back = after === undefined || read === undefined ? after === read : same(after, read);
          if (back) delete edits[field];
          else edits[field] = read === undefined ? {} : { read };
          rows[i] = { ...rows[i], aiEdits: Object.keys(edits).length ? edits : undefined };
        }
        // A notebook line shown only for context becomes a real change once someone gives it a value
        // (in place: same record and line); left with nothing again (an undo), it is shown for context again.
        if (rows[i].context && Object.keys(rows[i].values).length) rows[i] = { ...rows[i], context: undefined, fromContext: true };
        else if (rows[i].fromContext && !Object.keys(rows[i].values).length && !rows[i].personEdits) {
          const { fromContext: _, ...rest } = rows[i];
          rows[i] = { ...rest, context: true };
        }
      }
    }

    // Cells edited in the sheet since they were read: the sheet's value kept, or the proposal's written over it.
    for (const op of ops.sheet ?? []) {
      const i = find(op.ref);
      const row = rows[i];
      if (i < 0 || row.create || !(op.field in row.values) || !['sheet', 'proposal'].includes(op.use)) continue;
      const record = store.getRecord(row.recordId);
      if (editedInSheet(row, record, op.field)) rows[i] = decide(row, record, op.field, op.use, who);
    }

    // Doubtful cells marked checked (or unchecked) in the table, or by the assistant on the person's word.
    for (const op of ops.check ?? []) {
      const i = find(op.ref);
      if (i < 0 || !rows[i].doubts?.[op.field]) continue;
      rows[i] = setChecked(rows[i], op.field, op.checked !== false, who, op.how ?? (by === 'ai' ? 'chat' : 'table'));
    }

    const removing = new Set();
    for (const ref of ops.remove ?? []) {
      const i = find(ref);
      if (i < 0) continue;
      if (by === 'ai' && !force && Object.keys(rows[i].personEdits ?? {}).length) {
        out.conflicts.push({ ...where(i), field: null, message: 'The person edited this row in the table; it was kept' });
        continue;
      }
      removing.add(i);
    }
    rows = rows.filter((_, i) => !removing.has(i));

    const add = ops.add;
    if (add && ((add.changes ?? []).length || (add.newRows ?? []).length)) {
      const proposed = new Set(rows.filter(c => c.create).flatMap(c => uniqueKeys(c.sheet, c.values).map(k => k[2])));
      const drafted = draftChanges(add, { proposed, used });
      if (drafted.error) out.rejected.push({ message: drafted.error });
      else {
        // The assistant's rows (a page matched again keeps them).
        rows.push(...drafted.changes.map(({ dropped, ...c }) => (by === 'ai' ? { ...c, aiAdded: true } : c)));
        out.leftOut.push(...drafted.changes.flatMap(c => c.dropped ?? []));
      }
    }
    for (const { sheet } of ops.addEmpty ?? []) {
      if (!moduleMap.has(sheet)) continue;
      rows.push({ create: true, sheet, clientId: randomUUID(), recordId: null, row: null, label: '', before: {}, values: {}, replaceFormula: [], note: '' });
    }
    for (const i of written)
      out.rejected.push({ index: i, key: rowKey(changes[i]), label: changes[i].label, sheet: changes[i].sheet, message: 'Already written to the sheet: it stays as written' });
    if (rows.length > rowCap(rows)) out.rejected.push({ message: tooManyRows(rows.length) });
    out.leftOut = [...new Set(out.leftOut)];
    return { changes: rows, ...out };
  }

  /**
   * Saves a revised proposal (only while pending, and only over the revision it was read at:
   * the assistant's worker and the person's table write the same row from two threads): its
   * revision goes up and the Asistente tab follows it at once (`page`: the page whose edit it is,
   * which has it already). `also`: its page_json / view_json, written with it.
   * The new revision; null when it is no longer pending; false when someone revised it since it
   * was read (read it again and revise that).
   */
  function saveRevision(proposal, changes, by, reason = null, page = null, also = {}) {
    const columns = Object.keys(also).filter(c => c === 'page_json' || c === 'view_json');
    const row = db
      .prepare(
        `UPDATE ai_proposals SET changes_json = ?, reason = coalesce(?, reason), revision = revision + 1, updated_at = ?, last_by = ?${columns.map(c => `, ${c} = ?`).join('')}
         WHERE id = ? AND status = 'pending' AND revision = ? RETURNING revision`,
      )
      .get(json(changes), reason, now(), by, ...columns.map(c => also[c]), proposal.id, proposal.revision ?? 1);
    if (row) {
      changed(proposal.owner_id, page);
      return row.revision;
    }
    return db.prepare('SELECT status FROM ai_proposals WHERE id = ?').get(proposal.id)?.status === 'pending' ? false : null;
  }
  /** Apply refused while a rack deposit has a conflict on its grid. */
  const RACK_CONFLICT = 'Hay un conflicto en la cuadrícula de un rack (dos tubos en el mismo pocillo): resuélvelo allí antes de aplicar.';
  /** What the assistant hears when the person revised its proposal while it was revising it too. */
  const EDITED_MEANWHILE = 'The person edited the table meanwhile: get_proposal, then update again.';

  const ownProposal = (id, user) =>
    db.prepare('SELECT * FROM ai_proposals WHERE id = ? AND owner_id = ?').get(String(id ?? ''), owner(user));
  /**
   * Any person's proposal, for the app's table (Cambios propuestos): whoever has its chat on screen
   * can review, edit and apply it (a chat handed to someone else to finish). The assistant's own
   * tools still reach only the proposals of the person they act for.
   */
  const anyProposal = id => db.prepare('SELECT * FROM ai_proposals WHERE id = ?').get(String(id ?? ''));
  /** A proposal the assistant may read (get_proposal): the person's own, or a teammate's for those who edit proposals. */
  const readableProposal = (id, user) => ownProposal(id, user) ?? (EDITORS.includes(user?.role) ? anyProposal(id) : undefined);
  /** A proposal the person may see in the table: their own, or anyone's for those who may edit proposals. */
  const teamProposal = (id, user) => {
    const found = anyProposal(id);
    return found && (found.owner_id === owner(user) || EDITORS.includes(user.role)) ? found : undefined;
  };
  /** Whose proposals a T3 chat holds (or will): its proposals' owner, else the owner of the chat's T3 project. */
  function ownerOfChat(threadId) {
    const made = db.prepare('SELECT owner_id FROM ai_proposals WHERE t3_thread = ? LIMIT 1').get(threadId);
    if (made) return made.owner_id;
    const username = t3?.ownerOf?.(threadId);
    return username ? (db.prepare('SELECT id FROM users WHERE username = ?').get(username)?.id ?? null) : null;
  }
  const ownProposalListed = id =>
    db.prepare('SELECT p.*, t.title FROM ai_proposals p JOIN ai_threads t ON t.id = p.thread_id WHERE p.id = ?').get(id);
  /**
   * A proposal as Cambios propuestos lists it (with the conversation it comes from: its T3 chat, if
   * known), and a digest of it all: a page that holds it already gets only { id, digest, same: true }.
   */
  const listedView = (r, titles = new Map()) => {
    const source = (r.t3_thread && (titles.get(r.t3_thread)?.title ?? r.t3_title)) || r.title;
    const key = listedKey(r, source);
    const kept = listed.get(r.id);
    if (kept?.key === key && kept.patterns.every(([sheet, p]) => sheetPatterns(store, sheet) === p)) {
      // The most recently used last: the oldest go first when there are too many.
      listed.delete(r.id);
      listed.set(r.id, kept);
      return kept.out;
    }
    const view = {
      ...(isTable(r) ? tableView(r) : isSync(r) ? syncView(r) : proposalView({ id: r.id, changes: [], reason: r.reason, status: r.status }, r)),
      createdAt: r.created_at,
      source,
      chat: r.t3_thread || null,
    };
    const out = { ...view, digest: createHash('sha1').update(json(view)).digest('base64url').slice(0, 12) };
    // The formula notes read the usual formulas of their rows' sheets (worked out again at most once a minute).
    const patterns = [...new Set(view.changes.filter(c => c.formulaCells?.length && !c.create && c.row).map(c => c.sheet))].map(sheet => [
      sheet,
      sheetPatterns(store, sheet),
    ]);
    listed.delete(r.id);
    listed.set(r.id, { key, patterns, out, rows: (view.changes?.length ?? 0) + (view.rows?.length ?? 0) });
    let rows = 0;
    for (const entry of listed.values()) rows += entry.rows;
    for (const [id, entry] of listed) {
      if (listed.size <= LISTED_KEPT && rows <= LISTED_ROWS) break;
      listed.delete(id);
      rows -= entry.rows;
    }
    return out;
  };
  /**
   * A proposal without its rows, for a card nobody has scrolled to: what the list needs to place it
   * and to keep its room (`lean`: its rows, their first sheet and row), from its own row alone. The
   * page asks for the whole one (only=<id>) when it is seen.
   */
  function listedHead(r, titles) {
    const sync = isSync(r) ? syncView(r) : null;
    const spec = isTable(r) ? (parse(r.table_json) ?? {}) : null;
    const changes = sync || spec ? [] : (parse(r.changes_json) ?? []);
    const at = changes.reduce((min, c) => (c.row > 0 && c.row < min ? c.row : min), Infinity);
    const page = photoPage(parse(r.page_json ?? 'null')?.photos);
    const head = {
      id: r.id,
      ...(sync ? { kind: sync.kind } : spec ? { kind: 'table' } : {}),
      reason: r.reason ?? '',
      status: r.status,
      fields: [],
      types: {},
      revision: r.revision ?? 1,
      updatedAt: r.updated_at ?? null,
      lastBy: r.last_by ?? null,
      appliedAt: r.applied_at ?? null,
      applied: null,
      ...(page.photos ? { page: { kind: '', sheet: '', columns: [], keys: [], photos: page.photos } } : {}),
      changes: [],
      lean: {
        rows: sync ? 6 + (sync.sync.byFolder?.length ?? 0) : (spec?.rows?.length ?? changes.length),
        sheet: spec?.sheet ?? changes[0]?.sheet ?? '',
        ...(Number.isFinite(at) ? { row: at } : {}),
      },
      createdAt: r.created_at,
      source: (r.t3_thread && (titles.get(r.t3_thread)?.title ?? r.t3_title)) || r.title,
      chat: r.t3_thread || null,
    };
    return { ...head, digest: createHash('sha1').update(json(head)).digest('base64url').slice(0, 12) };
  }
  /** The first cards of a list as the page orders it (cards and byRows in ProposalsLive.vue): the ids of those in sight as it opens. */
  function firstCards(heads) {
    const open = heads.filter(h => ['pending', 'partial', 'needs_review', 'applying', 'queued', 'shown'].includes(h.status));
    const byRows = (a, b) =>
      a.lean.sheet.localeCompare(b.lean.sheet) ||
      (a.lean.row ?? Infinity) - (b.lean.row ?? Infinity) ||
      String(a.createdAt ?? '').localeCompare(String(b.createdAt ?? ''));
    return [...open.filter(h => h.kind === 'table'), ...open.filter(h => h.kind !== 'table').sort(byRows)]
      .slice(0, FIRST_CARDS)
      .map(h => h.id);
  }
  /**
   * The proposals of a list as Cambios propuestos shows them (listedView); those whose digest the
   * page holds (`have`) only as { id, digest, same }. Built one by one, the thread answering others
   * in between (a long proposal takes a while). `full`: a page that asks for a card's rows when it is
   * seen: whole only these ids and the first cards of the list, the others as heads (listedHead);
   * null: all whole.
   */
  async function listedViews(rows, titles = new Map(), have = new Set(), full = null) {
    const out = [];
    let turn = performance.now();
    const heads = full ? new Map(rows.map(r => [r.id, listedHead(r, titles)])) : null;
    const whole = full ? new Set([...full, ...firstCards([...heads.values()])]) : null;
    for (const r of rows) {
      if (whole && !whole.has(r.id)) {
        const h = heads.get(r.id);
        out.push(have.has(h.digest) ? { id: h.id, digest: h.digest, same: true } : h);
        continue;
      }
      if (performance.now() - turn > TURN_MS) {
        await new Promise(resolve => setImmediate(resolve));
        turn = performance.now();
      }
      const p = listedView(r, titles);
      out.push(have.has(p.digest) ? { id: p.id, digest: p.digest, same: true } : p);
    }
    return out;
  }
  /**
   * The views' worker (server/assistant-host.mjs sets it): the app's thread hands it the rows and
   * gets the views back, answering people meanwhile. Without it (tests, a worker that keeps failing)
   * they are built here.
   */
  let views = null;
  async function listedList(rows, titles, have, full = null) {
    if (views && rows.length)
      try {
        return await views.list(rows, titles, have, full);
      } catch (e) {
        console.error('Proposal views (worker):', e.message);
      }
    return listedViews(rows, titles, have, full);
  }
  const listedOne = async r => (await listedList([r], new Map(), new Set()))[0];
  /**
   * Proposals as Cambios propuestos last got them (listedView), by id: the list is asked again on
   * every change of any of the person's proposals (a new one, an edit), and a long one takes a
   * second or more to build, so each is built again only when something it reads changed: its
   * own row, the local copy and its history (store.copyVersion), the checks' findings, the day,
   * the sheets' columns, its chat's title. The most recently used last. (Kept by the thread that
   * builds them: the views' worker, where there is one.)
   */
  const listed = new Map();
  const LISTED_KEPT = 120;
  /** The cards a list sends whole to a page that asks for the others' rows when they are seen. */
  const FIRST_CARDS = 2;
  const LISTED_ROWS = 30_000;
  const objectIds = new WeakMap();
  let objectCount = 0;
  const idOf = o => (o && typeof o === 'object' ? (objectIds.get(o) ?? objectIds.set(o, ++objectCount).get(o)) : 0);
  function listedKey(r, source) {
    const open = !isTable(r) && r.status === 'pending';
    return [
      createHash('sha1').update(json(r)).digest('base64url'),
      source,
      store.copyVersion?.() ?? Math.random(),
      ecuadorDay(),
      open ? idOf(issuesByRecord(store, { ready: true })) : '-',
      [...(store.layouts?.values() ?? [])].map(idOf).join(','),
      // The other pending proposals holding its rows (said above its table).
      open ? json(overlapsOfRow(r)) : '-',
      open ? protectionStamp() : '-',
    ].join('\u0000');
  }

  /**
   * What the sheet did to a pending proposal's row since it was drafted (`since`):
   * its cells edited there (server/sheet-edits.mjs) with who and when, and for a
   * new row, its pre-made row taken (`inUse`: takenRows of its proposal). Empty
   * for a row the sheet left alone. `editOf`: who edited a cell last (lastEditsOf), read for all the
   * proposal's rows at once.
   */
  function sheetState(change, since, inUse = null, editOf = (recordId, field) => lastEdit(db, recordId, field, since)) {
    if (change.create) {
      const taken = takenRow(store, change, inUse);
      return taken ? { rowTaken: { row: taken.row, label: taken.label, ...editOf(taken.recordId, 'Insectary_ID') } } : {};
    }
    const record = currentRecord(store, change);
    const edited = sheetChangesOf(change, record);
    if (!Object.keys(edited).length) return {};
    return {
      sheetChanged: Object.fromEntries(
        Object.entries(edited).map(([field, cell]) => [field, { ...cell, ...editOf(record.id, field) }]),
      ),
    };
  }

  /** lastEditsOf the rows of a proposal, those its new rows' IDs are in use at included. */
  const editsOf = (changes, since, inUse) =>
    lastEditsOf(db, [...changes.map(c => (c.create ? null : c.recordId)), ...[...inUse.values()].map(r => r.recordId)], since);

  /**
   * A proposal row as the sheet has its record now: a row whose record a sync replaced (the
   * same sheet row and label, a new record) reads that one. Its key stays the one it was made with.
   */
  function withCurrentRecord(change, created = {}) {
    if (change.create || change.placeholder || !change.recordId) return change;
    const record = currentRecord(store, change, created);
    return record && record.id !== change.recordId ? { ...change, key: change.key ?? rowKey(change), recordId: record.id } : change;
  }

  /** The rows of a proposal as the assistant reads them: index, values with readable dates, the person's edits. */
  function proposalTable(changes, proposal = null) {
    const open = proposal?.status === 'pending';
    const inUse = open ? takenRows(store, changes) : new Map();
    const editOf = open ? editsOf(changes, proposal.created_at, inUse) : undefined;
    // Cells edited in the sheet since they were read: who and when once for the row, the cells that
    // now hold what the row proposes counted (`asProposed`), the others with what was read, what the
    // sheet has and what is proposed. Applying keeps the sheet's value unless the person chose
    // (`applying` on those cells).
    const sheetOf = c => {
      const state = open && !c.context ? sheetState(c, proposal.created_at, inUse, editOf) : {};
      let sheetChanged = null;
      if (state.sheetChanged) {
        const edits = Object.entries(state.sheetChanged);
        const by = [...new Set(edits.map(([, e]) => e.by ?? (e.source ? (e.source === 'app' ? 'app' : 'Google Sheets') : null)).filter(Boolean))];
        const at = edits
          .map(([, e]) => e.at)
          .filter(Boolean)
          .sort()
          .at(-1);
        let asProposed = 0;
        const cells = {};
        for (const [f, e] of edits) {
          const applying = e.again
            ? 'edited again after the person chose: not applied until they look'
            : e.use === 'proposal'
              ? 'yours, over the sheet (the person chose)'
              : null;
          if (!applying && same(e.now, c.values[f])) {
            asProposed++;
            continue;
          }
          cells[f] = {
            read: readable(c.sheet, f, e.read),
            now: readable(c.sheet, f, e.now),
            proposed: readable(c.sheet, f, c.values[f] ?? null),
            ...(applying ? { applying } : {}),
          };
        }
        sheetChanged = {
          ...(by.length ? { by: by.join(', ') } : {}),
          ...(at ? { at } : {}),
          ...(asProposed ? { asProposed } : {}),
          ...(Object.keys(cells).length ? { cells } : {}),
        };
      }
      return {
        ...(sheetChanged ? { sheetChanged } : {}),
        ...(state.rowTaken ? { rowTaken: `row ${state.rowTaken.row} is in use now (${state.rowTaken.label}): this new row is left out` } : {}),
      };
    };
    return changes.map((c, index) => ({
      index,
      sheet: c.sheet,
      label: c.label,
      ...(c.create ? { create: true } : { row: c.row, recordId: c.recordId }),
      ...(c.context ? { context: 'already in the sheet: shown for context, never written' } : {}),
      // An existing row's cell to be emptied reads as it is given: { clear: true } (null means no change).
      values: Object.fromEntries(
        Object.entries(c.values).map(([f, v]) => [f, v === null && !c.create ? { clear: true } : readable(c.sheet, f, v)]),
      ),
      ...(c.note ? { note: c.note } : {}),
      ...(c.highlight ? { highlight: true } : {}),
      // Doubtful cells (match_notebook): unchecked ones must be checked by the person before applying.
      ...(c.doubts && Object.keys(c.doubts).some(f => f in c.values)
        ? {
            doubtful: Object.fromEntries(
              Object.entries(c.doubts)
                .filter(([f]) => f in c.values)
                .map(([f, d]) => [
                  f,
                  {
                    alternatives: (d.alternatives ?? []).map(a => readable(c.sheet, f, a)),
                    ...(d.reason ? { reason: d.reason } : {}),
                    checked: !!d.checked || !!c.personEdits?.[f],
                  },
                ]),
            ),
          }
        : {}),
      // Cells match_notebook could not read: the person fills them (filled: a value was given since).
      ...(c.unreadable && Object.keys(c.unreadable).length
        ? {
            unreadable: Object.fromEntries(
              Object.entries(c.unreadable).map(([f, u]) => [
                f,
                {
                  ...(u?.reason ? { reason: u.reason } : {}),
                  ...(u?.partial?.length ? { partial: u.partial } : {}),
                  filled: f in c.values,
                },
              ]),
            ),
          }
        : {}),
      ...(c.personEdits
        ? {
            personEdits: Object.fromEntries(
              Object.entries(c.personEdits).map(([f, m]) => [
                f,
                {
                  // A cell the person set back: an existing row keeps the sheet's value, a new row's stays empty.
                  value:
                    f in c.values
                      ? readable(c.sheet, f, c.values[f])
                      : c.create
                        ? 'left empty (not written)'
                        : 'no change (keep the sheet value)',
                  youProposed: 'ai' in m ? readable(c.sheet, f, m.ai) : 'no change',
                },
              ]),
            ),
          }
        : {}),
      ...sheetOf(c),
    }));
  }

  /**
   * { lookAt } about a proposal's rows (`only`: these indexes), or nothing when there is nothing to say.
   * `known`: the newest scan of the checks there is (latestIssues): never waited for here.
   */
  function lookAtRows(changes, known = null, only = null) {
    const look = lookAt(store, changes, { only, known, formulaEmpty: speciesLeftEmpty(changes, only) });
    return look ? { lookAt: look } : {};
  }

  /**
   * Insectary_data rows with a clutch whose SPECIES formula will give nothing (the clutch is not in
   * Insectary_stocks yet, or has no species there) and that write no species: [{ index, field, clutch }].
   */
  function speciesLeftEmpty(changes, only = null) {
    const session = formulaReader.session();
    const out = [];
    changes.forEach((c, index) => {
      if (only && !only.has(index)) return;
      if (c.sheet !== 'Insectary_data' || c.context || c.placeholder || c.gap || 'SPECIES' in (c.values ?? {})) return;
      // An existing row only when the proposal gives it its clutch (an old gap is Revisión's).
      if (!c.create && !('CLUTCH NUMBER' in (c.values ?? {}))) return;
      const record = c.create ? null : currentRecord(store, c);
      const clutch = c.values?.['CLUTCH NUMBER'] ?? record?.values?.['CLUTCH NUMBER'];
      if (isNone(clutch)) return;
      const target = c.create ? premadeRecordOf(c) : record;
      if (!target?.formulas?.SPECIES) return;
      const { gives, fallback } = rowFormulaGives(c, target, session);
      if (fallback.includes('SPECIES') || !('SPECIES' in gives) || !(isNone(gives.SPECIES) || isFormulaError(gives.SPECIES))) return;
      out.push({ index, field: 'SPECIES', clutch });
    });
    return out;
  }

  /**
   * The rows of a proposal's table that wait for a look: cells the person edited, doubtful
   * cells not checked (with the value proposed), unreadable cells still empty, cells edited
   * in the sheet since, a new row whose pre-made row was taken.
   */
  function attentionRows(table) {
    return table.flatMap(v => {
      const doubtful = Object.entries(v.doubtful ?? {}).filter(([, d]) => !d.checked);
      const unreadable = Object.entries(v.unreadable ?? {}).filter(([, u]) => !u.filled);
      const need = {
        ...(v.personEdits ? { personEdits: v.personEdits } : {}),
        ...(doubtful.length ? { doubtful: Object.fromEntries(doubtful.map(([f, d]) => [f, { value: v.values[f], ...d }])) } : {}),
        ...(unreadable.length ? { unreadable: Object.fromEntries(unreadable) } : {}),
        ...(v.sheetChanged ? { sheetChanged: v.sheetChanged } : {}),
        ...(v.rowTaken ? { rowTaken: v.rowTaken } : {}),
      };
      return Object.keys(need).length ? [{ index: v.index, label: v.label, ...need }] : [];
    });
  }

  /**
   * Rows as the tools answer them, without what repeats: the sheet said once when they share it
   * (`sheet`), and a row's recordId only where its label does not name it (none, or shared).
   */
  function slimRows(rows) {
    const one = rows.length > 0 && rows.every(r => r.sheet === rows[0].sheet);
    const labels = new Map();
    for (const r of rows) labels.set(r.label, (labels.get(r.label) ?? 0) + 1);
    return {
      ...(one ? { sheet: rows[0].sheet } : {}),
      rows: rows.map(({ sheet, recordId, ...rest }) => ({
        ...rest,
        ...(one ? {} : { sheet }),
        ...(recordId && (!rest.label || labels.get(rest.label) > 1) ? { recordId } : {}),
      })),
    };
  }

  /**
   * What a revision changed, as update_proposal answers it: for each row whose view changed, the
   * cells it set (`set`; a new row, or one changed otherwise, as get_proposal full shows it), the
   * rows taken out (their old index) and then every row's label by its new index, how many rows
   * there are and how many doubtful cells wait unchecked.
   */
  function revisedRows(old, fresh, table, proposal) {
    const plain = view => {
      const rest = { ...view };
      delete rest.index;
      return json(rest);
    };
    const before = new Map(proposalTable(old, proposal).map((v, i) => [rowKey(old[i]), v]));
    const kept = new Set(fresh.map(rowKey));
    const changed = table.filter((v, i) => !before.has(rowKey(fresh[i])) || plain(before.get(rowKey(fresh[i]))) !== plain(v));
    // Rows whose only news is the same cells set to the same values ("29 rows: CAM_ID=NA"): one
    // entry with their indexes and labels instead of each row in full.
    const groups = new Map();
    for (const v of changed) {
      const set = sameCells(before.get(rowKey(fresh[v.index])), v);
      if (!set) continue;
      const key = json(Object.entries(set).sort(([a], [b]) => (a < b ? -1 : 1)));
      groups.set(key, [...(groups.get(key) ?? []), { v, set }]);
    }
    const same = [...groups.values()].filter(g => g.length >= SAME_CHANGE_ROWS);
    const grouped = new Set(same.flatMap(g => g.map(({ v }) => v.index)));
    const removed = old.flatMap((c, i) => (kept.has(rowKey(c)) ? [] : [{ index: i, label: c.label }]));
    const doubtful = uncheckedDoubts(fresh).length;
    // A row whose cells, note or mark are all that changed: those, not the whole row again.
    const delta = v => {
      const was = before.get(rowKey(fresh[v.index]));
      if (!was) return null;
      for (const k of new Set([...Object.keys(was), ...Object.keys(v)]))
        if (!['index', 'values', 'note', 'highlight'].includes(k) && json(was[k]) !== json(v[k])) return null;
      const set = {};
      for (const [f, value] of Object.entries(v.values)) if (json(value) !== json(was.values[f])) set[f] = value;
      for (const f of Object.keys(was.values)) if (!(f in v.values)) set[f] = null;
      return {
        index: v.index,
        label: v.label,
        ...(Object.keys(set).length ? { set } : {}),
        ...(json(was.note) !== json(v.note) ? { note: v.note ?? null } : {}),
        ...(json(was.highlight) !== json(v.highlight) ? { highlight: !!v.highlight } : {}),
      };
    };
    const whole = [];
    const cells = [];
    for (const v of changed) {
      if (grouped.has(v.index)) continue;
      const d = delta(v);
      if (d) cells.push(d);
      else whole.push(v);
    }
    const slim = slimRows(whole);
    return {
      rows: fresh.length,
      ...(whole.length && slim.sheet ? { sheet: slim.sheet } : {}),
      changed: [...cells, ...slim.rows].sort((a, b) => a.index - b.index),
      ...(same.length
        ? {
            sameChange: same.map(g => ({
              rows: g.length,
              values: g[0].set,
              indexes: g.map(({ v }) => v.index),
              labels: rangesOf(g.map(({ v }) => v.label)),
            })),
          }
        : {}),
      ...(removed.length ? { removed, labels: fresh.map(c => c.label) } : {}),
      ...(doubtful ? { doubtfulUnchecked: doubtful } : {}),
    };
  }

  /**
   * The cells a revision set on a row when that is all that changed in its view (the values it
   * now proposes; null: a change taken back), or null when anything else changed with them.
   */
  function sameCells(was, now) {
    if (!was) return null;
    const keys = new Set([...Object.keys(was), ...Object.keys(now)]);
    for (const k of keys) if (k !== 'index' && k !== 'values' && json(was[k]) !== json(now[k])) return null;
    const set = {};
    for (const [f, v] of Object.entries(now.values)) if (json(v) !== json(was.values[f])) set[f] = v;
    for (const f of Object.keys(was.values)) if (!(f in now.values)) set[f] = null;
    return Object.keys(set).length ? set : null;
  }

  /** A needs_review check as get_proposal gives it: few cells one by one, many as their rows and columns. */
  function sheetCheckOf(check) {
    const differ = check?.differ ?? [];
    if (differ.length <= 20) return check;
    const rows = new Map();
    for (const d of differ) {
      const key = `${d.index}`;
      if (!rows.has(key)) rows.set(key, { index: d.index, label: d.label, row: d.row, fields: [], sheetEmpty: true });
      const r = rows.get(key);
      r.fields.push(d.field);
      if (d.sheet !== null && d.sheet !== '') r.sheetEmpty = false;
    }
    return { at: check.at, matched: check.matched, differing: check.count ?? differ.length, rows: [...rows.values()] };
  }

  /**
   * get_proposal: its state and the rows that wait for a look (attentionRows), each row's
   * label by index; `full`: every row as the table shows it, from row `offset` on, as many
   * as fit in one answer.
   */
  /**
   * The calling chat's project folder (T3: the thread of this tool call), for the files of its work/
   * (linesFile, saveLines): a person's own, or any for an admin (the eval and lab workspaces). T3 may
   * record the call a moment late: asked again for up to `chatRootWaitMs`.
   */
  async function chatRootOf(context) {
    const toolUseId = context.t3?.toolUseId;
    if (!t3?.workspaceOf || !toolUseId) return null;
    const end = Date.now() + (config.chatRootWaitMs ?? 2000);
    for (;;) {
      const id = t3.threadOfToolUse(toolUseId, ago(now(), 10 * 60_000));
      const root = id ? t3.workspaceOf(id) : null;
      if (root) return basename(root) === context.user?.username || context.user?.role === 'admin' ? root : null;
      if (Date.now() >= end) return null;
      await new Promise(resolve => setTimeout(resolve, 250));
    }
  }

  async function getProposal(args, context) {
    const proposal = readableProposal(args.proposalId, context.user);
    if (!proposal) return { error: 'Proposal not found' };
    if (isTable(proposal)) return { error: NOT_A_PROPOSAL };
    if (isSync(proposal)) {
      const { add: _add, only: _only, ...card } = parse(proposal.sync_json) ?? {};
      const about = { proposalId: proposal.id, status: proposal.status, ...proposalLink(proposal.id, proposal.t3_thread) };
      if (card.type) return { ...about, ...card, ...(args.full === true ? { full: 'This card is the same with or without full.' } : {}) };
      const kind = { kind: 'photo folders read for Photo_links (sync_photo_links)' };
      // A reading as sync_photo_links answered it (counts, a few examples); `full`: the whole card.
      if (args.full === true) return { ...about, ...kind, ...card };
      const { scan: _scan, next, ...shown } = readingBrief(proposal.id, card);
      return { ...about, ...kind, ...shown, ...(proposal.status === 'pending' && next ? { next } : {}), more: 'full: true gives every example' };
    }
    // A notebook page's proposal as a reader's file in the person's workspace, to match the page again.
    if (args.saveLines) {
      const page = proposalPage(proposal, id => store.getRecord(id));
      if (page.error) return { error: `saveLines: ${page.error}` };
      // The person's own workspace first; T3 is asked for the calling chat's folder only when that fails (as matchNotebook).
      const workspace = { workspaces, username: context.user?.username };
      let saved = writeLinesFile(String(args.saveLines).trim(), page.file, workspace);
      if (saved.error) {
        const chatRoot = await chatRootOf(context);
        if (chatRoot) saved = writeLinesFile(String(args.saveLines).trim(), page.file, { ...workspace, chatRoot });
      }
      if (saved.error) return saved;
      return {
        proposalId: proposal.id,
        linesFile: String(args.saveLines).trim(),
        lines: page.file.lines.length,
        ...(page.left.length ? { notInFile: page.left.slice(0, 20), notInFileNote: 'Rows of the sheet that are no line of the page' } : {}),
      };
    }
    const changes = parse(proposal.changes_json) ?? [];
    const table = proposalTable(changes, proposal);
    const photos = (parse(proposal.page_json ?? 'null')?.photos ?? []).map(p => ({ file: p.file, rotate: p.rotate ?? 0 }));
    const head = {
      proposalId: proposal.id,
      ...proposalLink(proposal.id, chatOf(proposal, context)),
      // A teammate's proposal: read here, changed only by them (or from the table by whoever has it on screen).
      ...(proposal.owner_id !== owner(context.user) ? { by: personName(proposal.owner_id), readOnly: true } : {}),
      ...(proposal.t3_title ? { chatTitle: proposal.t3_title } : {}),
      status: proposal.status,
      ...closedOf(proposal),
      ...(proposal.status === 'applied' ? writtenParts(changes) : {}),
      revision: proposal.revision,
      reason: proposal.reason,
      createdAt: proposal.created_at,
      lastChangedBy: proposal.last_by ?? 'ai',
      ...(proposal.updated_at ? { updatedAt: proposal.updated_at } : {}),
      ...(photos.length ? { photos } : {}),
      // Applied one sheet at a time: the sheets whose rows are written already.
      ...(proposal.status === 'pending' && changes.some(c => c.applied)
        ? { writtenSheets: [...new Set(changes.filter(c => c.applied).map(c => c.sheet))] }
        : {}),
      // Why its last apply failed (pending again when nothing was written).
      ...(proposal.last_error_json ? { lastError: withoutMsgs(parse(proposal.last_error_json)) } : {}),
      // needs_review: what the sheet holds of it, as compared after the last sync.
      ...(proposal.status === 'needs_review' && proposal.check_json ? { sheetCheck: sheetCheckOf(parse(proposal.check_json)) } : {}),
    };
    const contextRows = changes.filter(c => c.context).length;
    const verdict = proposal.status === 'pending' ? sheetVerdict(changes, table) : {};
    if (args.full === true) {
      const from = Math.min(Math.max(Number(args.offset) || 0, 0), table.length);
      // Rows only shown for context (already in the sheet, never written) are counted, not listed, unless marked.
      const { rows: listed, sameChange } = sameRows(table.slice(from).filter(v => !v.context || v.highlight));
      const more = shown =>
        shown < listed.length
          ? { truncated: true, next: `Rows ${listed[shown].index}–${table.length - 1} not shown: get_proposal with full: true and offset: ${listed[shown].index}` }
          : {};
      // One sheet said once, for the rows and the sameChange entries.
      const one = table.length > 0 && table.every(v => v.sheet === table[0].sheet) ? table[0].sheet : null;
      const same = one ? sameChange.map(({ sheet: _sheet, ...g }) => g) : sameChange;
      const out = { ...head, ...verdict, total: table.length, ...(one ? { sheet: one } : {}), ...(contextRows ? { contextRows } : {}), ...(same.length ? { sameChange: same } : {}) };
      return fitList({ ...out, ...slimRows(listed) }, 'rows', RESULT_BUDGET - 500, more).out;
    }
    const attention = attentionRows(table);
    return {
      ...head,
      ...verdict,
      rows: table.length,
      labels: table.map(v => v.label),
      ...(contextRows ? { contextRows } : {}),
      attention,
      ...(proposal.status === 'pending' ? lookAtRows(changes, await latestIssues(store)) : {}),
      ...orderDiffers(proposal),
    };
  }

  /**
   * get_proposal full's rows, those that say the same (the same cells set to the same values, the
   * same note and marks) as one `sameChange` entry from SAME_CHANGE_ROWS rows on, as update_proposal
   * answers them: { rows: the others, sameChange: [{ rows, sheet, values, …, indexes, labels }] }.
   */
  function sameRows(table) {
    const groups = new Map();
    for (const v of table) {
      const { index: _index, label: _label, row: _row, recordId: _recordId, ...rest } = v;
      const key = json(rest);
      groups.set(key, [...(groups.get(key) ?? []), v]);
    }
    const same = [...groups.values()].filter(g => g.length >= SAME_CHANGE_ROWS);
    const grouped = new Set(same.flat().map(v => v.index));
    return {
      rows: table.filter(v => !grouped.has(v.index)),
      sameChange: same.map(g => {
        const { index: _index, label: _label, row: _row, recordId: _recordId, ...shared } = g[0];
        return { rows: g.length, ...shared, indexes: rangesOf(g.map(v => v.index)), labels: rangesOf(g.map(v => v.label)) };
      }),
    };
  }

  /**
   * One line on what the sheet holds of a pending proposal whose rows were edited there since it
   * was drafted (or whose new rows' pre-made rows are in use): { inSheet }, or nothing.
   */
  function sheetVerdict(changes, table) {
    const edited = table.filter(v => v.sheetChanged);
    const taken = table.filter(v => v.rowTaken).length;
    if (!edited.length && !taken) return {};
    const { cells, inSheet } = inSheetOf(changes);
    const other = edited.reduce((n, v) => n + Object.keys(v.sheetChanged.cells ?? {}).length, 0);
    const people = [...new Set(edited.flatMap(v => v.sheetChanged.by?.split(', ') ?? []))];
    const by = people.length ? ` (by ${people.join(', ')})` : '';
    const rows = table.filter(v => !v.context && !changes[v.index]?.applied).length;
    if (cells && inSheet === cells)
      return { inSheet: `All ${cells} cells it writes are in the sheet already${by}: applying it changes nothing.` };
    const left = Math.max(cells - inSheet - other, 0);
    return {
      inSheet:
        `${edited.length} of its ${rows} rows edited in the sheet since it was drafted${by}: ${inSheet} of its ${cells} cells hold what it proposes` +
        `${other ? `, ${other} another value` : ''}${left ? `, ${left} still to write` : ''}${taken ? `; ${taken} new rows' pre-made rows are in use` : ''}.`,
    };
  }

  /** A person's name in answers about the team's proposals (their id when the app does not know it). */
  function personName(ownerId) {
    try {
      return db.prepare('SELECT display_name FROM users WHERE id = ?').get(ownerId)?.display_name || ownerId;
    } catch {
      return ownerId; // No users table (tests of the assistant alone).
    }
  }
  /** How a proposal left review: applied (when, by whom), or discarded / closed (when, by the person or the assistant). */
  function closedOf(p) {
    if (p.status === 'applied') {
      const last = (parse(p.applies_json ?? 'null') ?? []).at(-1);
      return { appliedAt: p.applied_at ?? last?.at ?? null, ...(last?.by ? { appliedBy: last.by } : {}) };
    }
    if (p.status === 'discarded' || p.status === 'closed') {
      // A rack deposit pasted into the sheet by hand («Aplicado a mano»): who and when, nothing written by the app.
      const manual = p.page_json ? parse(p.page_json)?.deposit?.manual : null;
      return { closedAt: p.updated_at ?? p.created_at, closedBy: p.last_by === 'ai' ? 'assistant' : 'person', ...(manual ? { appliedByHand: { by: manual.by, at: manual.at } } : {}) };
    }
    return {};
  }
  /** The statuses of proposals and tables still open: waiting for the person, for Google, or for a look. */
  const OPEN = ['pending', 'applying', 'queued', 'needs_review', 'shown'];
  const STATUSES = [...OPEN, 'applied', 'discarded', 'closed'];
  /** A date as list_proposals takes it (YYYY-MM-DD or d/m/yyyy) in the form the proposals keep, or null. */
  function sinceDate(value) {
    const text = String(value ?? '').trim();
    if (/^\d{4}-\d{2}-\d{2}/.test(text)) return text.slice(0, 10);
    const dmy = /^(\d{1,2})\/(\d{1,2})\/(\d{2}|\d{4})$/.exec(text);
    if (!dmy) return null;
    const year = dmy[3].length === 2 ? `20${dmy[3]}` : dmy[3];
    return `${year}-${dmy[2].padStart(2, '0')}-${dmy[1].padStart(2, '0')}`;
  }

  /**
   * list_proposals: the proposals and tables of the chat calling (all chats' open ones when it is
   * not known, or asked). Filters (status, sheet, id, photo, since, chat) look through all the
   * person's chats; `team`: everyone's (read-only for the assistant, with who drafted each).
   * Each entry says what a get_proposal would be read for: its state, who changed it last, the
   * cells the person edited and the doubtful ones left, and how it was closed.
   */
  function listProposals(args, context) {
    const text = v => (v === undefined || v === null ? '' : String(v).trim());
    const team = args.team === true && EDITORS.includes(context.user?.role);
    const filtered = team || ['status', 'sheet', 'id', 'photo', 'since', 'chat'].some(k => text(args[k]));
    const here = !args.allChats && !filtered && context.t3 ? (chatOfCall(context)?.id ?? null) : null;
    const asked = text(args.status).toLowerCase();
    const statuses = !asked ? OPEN : asked === 'any' ? STATUSES : asked.split(/[\s,]+/).filter(Boolean);
    const unknown = statuses.filter(s => !STATUSES.includes(s));
    if (unknown.length) return { error: `Unknown status ${unknown.join(', ')}: ${STATUSES.join(', ')} or any` };
    const since = text(args.since) ? sinceDate(args.since) : null;
    if (text(args.since) && !since) return { error: 'since: a date, YYYY-MM-DD or d/m/yyyy' };
    const where = [...(team ? [] : ['owner_id = ?']), ...(here ? ['t3_thread = ?'] : []), ...(text(args.chat) ? ['t3_thread LIKE ?'] : [])];
    if (since) where.push('coalesce(updated_at, created_at) >= ?');
    const params = [
      ...(team ? [] : [owner(context.user)]),
      ...(here ? [here] : []),
      ...(text(args.chat) ? [`${text(args.chat).replace(/[%_]/g, '')}%`] : []),
      ...(since ? [since] : []),
    ];
    const select = `SELECT * FROM ai_proposals WHERE ${[...where, '1'].join(' AND ')}`;
    const order = 'ORDER BY created_at DESC, rowid DESC';
    const of = list => `status IN (${list.map(() => '?').join(',')})`;
    const rows = here
      ? [
          ...db.prepare(`${select} AND ${of(OPEN)} ${order} LIMIT 50`).all(...params, ...OPEN),
          ...db.prepare(`${select} AND NOT ${of(OPEN)} ${order} LIMIT 10`).all(...params, ...OPEN),
        ]
      : db.prepare(`${select} AND ${of(statuses)} ${order} LIMIT 2000`).all(...params, ...statuses);
    // The filters a proposal's rows answer: a sheet, a row's ID in the sheet, a notebook photo.
    const sheet = text(args.sheet).toLowerCase();
    const id = text(args.id).toUpperCase();
    const photo = text(args.photo).toLowerCase();
    const parts = r => {
      const spec = r.table_json ? (parse(r.table_json) ?? {}) : null;
      const changes = spec ? [] : (parse(r.changes_json) ?? []);
      return { spec, changes, sheets: spec ? [spec.sheet] : isSync(r) ? ['Photo_links'] : [...new Set(changes.map(c => c.sheet))] };
    };
    const fits = (r, { spec, changes, sheets }) =>
      (!sheet || sheets.some(s => String(s).toLowerCase() === sheet)) &&
      (!id ||
        (spec
          ? Object.values(spec.labels ?? {}).some(l => String(l).trim().toUpperCase() === id)
          : changes.some(c => String(c.label ?? '').trim().toUpperCase() === id || c.recordId === text(args.id)))) &&
      (!photo || (parse(r.page_json ?? 'null')?.photos ?? []).some(p => String(p.file ?? '').toLowerCase().includes(photo)));
    const limit = Math.min(Math.max(Number(args.limit) || 30, 1), 100);
    const found = [];
    let total = 0;
    for (const r of rows) {
      const read = parts(r);
      if (filtered && !fits(r, read)) continue;
      total++;
      if (here || found.length < limit) found.push([r, read]);
    }
    const mine = owner(context.user);
    const entry = (r, { spec, changes, sheets }) => {
      const personEdits = changes.reduce((n, c) => n + Object.keys(c.personEdits ?? {}).length, 0);
      const doubtful = r.status === 'pending' ? uncheckedDoubts(changes).length : 0;
      return {
        ...(spec ? { tableId: r.id, kind: 'table (show_rows)' } : { proposalId: r.id }),
        ...(isSync(r) ? { kind: 'photo folders read for Photo_links (sync_photo_links)' } : {}),
        status: r.status,
        reason: r.reason,
        rows: spec ? (spec.rows ?? []).length : isSync(r) ? (parse(r.sync_json)?.total ?? 0) : changes.length,
        sheets,
        ...(r.owner_id !== mine ? { by: personName(r.owner_id), readOnly: true } : {}),
        ...(r.t3_thread && r.t3_thread !== here ? { chat: r.t3_thread, ...(r.t3_title ? { chatTitle: r.t3_title } : {}) } : {}),
        createdAt: r.created_at,
        ...(r.updated_at && r.updated_at !== r.created_at ? { updatedAt: r.updated_at, lastChangedBy: r.last_by ?? 'ai' } : {}),
        ...(personEdits ? { personEdits } : {}),
        ...(doubtful ? { doubtfulUnchecked: doubtful } : {}),
        ...closedOf(r),
        link: proposalLink(r.id).link,
      };
    };
    const head = here
      ? { chat: here, chatLink: chatProposalsLink(here) }
      : { chat: text(args.chat) || 'all chats', ...(team ? { team: true } : {}), statuses, found: total };
    const more = shown => (shown < total ? { truncated: true, next: `${total - shown} more: narrow the filters (since, sheet, id), or limit up to 100` } : {});
    const { rows: proposals, ...table } = tableOf(found.map(([r, read]) => entry(r, read)), { keep: ['proposalId', 'link'] });
    return fitList({ ...head, ...table, proposals, ...(here ? {} : more(found.length)) }, 'proposals', RESULT_BUDGET - 500, more).out;
  }

  // ------------------------------------------------------------ tables of rows (show_rows)
  /*
   * A table the assistant shows the person beside the chat: rows of one sheet,
   * the columns it chose and its notes. Kept as a row of ai_proposals (so it
   * is listed, linked to its T3 chat and followed live like a proposal) with
   * `table_json` and no changes; its status is 'shown', then 'closed', never
   * 'pending', so nothing can apply it. It keeps the rows' IDs, not their
   * values: the panel reads them from the sheet's copy each time.
   */
  const isTable = proposal => !!proposal?.table_json;
  const NOT_A_PROPOSAL = 'That is a table shown with show_rows: it changes nothing. Draft changes with propose_changes.';

  /** The rows a show_rows call names, in sheet order: { ids, missing } or { error }. */
  function tableRows(sheet, args) {
    const ids = new Set();
    const missing = [];
    const recordIds = Array.isArray(args.recordIds) ? args.recordIds.slice(0, 2000) : [];
    // App recordIds, or the rows' IDs in the sheet (W2B).
    const named = resolveRows(store, recordIds, { sheet });
    for (const p of named.problems) {
      if (p.kind === 'missing') missing.push(clip(typeof p.ref === 'object' ? JSON.stringify(p.ref) : p.ref, 120));
      else return { error: / is in \S+, not \S+$/.test(p.error) ? `${p.error}: one sheet per table` : p.error };
    }
    for (const id of named.ids) if (id) ids.add(id);
    const query = args.filters !== undefined || args.field !== undefined || args.values !== undefined;
    if (query) {
      const out = selectRecords(store, { module: sheet, field: args.field, values: args.values, filters: args.filters });
      if (out.error) return { error: out.error };
      for (const { record } of out.rows) ids.add(record.id);
      missing.push(...(out.missing ?? []));
    }
    if (!recordIds.length && !query) return { error: 'Give the rows: recordIds, filters, or field + values' };
    if (ids.size > TABLE_ROWS)
      return {
        error: `${ids.size} rows match; a table holds at most ${TABLE_ROWS}. Narrow the filters (a species, a period), or show it in parts.`,
      };
    if (!ids.size)
      return { error: `No rows found${missing.length ? ` (not found: ${missing.slice(0, 20).join(', ')})` : ''}` };
    const rowOf = id => store.getRecord(id)?.row ?? Infinity;
    return { ids: [...ids].sort((a, b) => rowOf(a) - rowOf(b)), missing };
  }

  /** The columns of a table: the ones asked (checked), else the ID columns and then the filled ones. */
  function tableColumns(mod, ids, args, noted) {
    const known = new Set(mod.fields.map(f => f.key));
    if (args.columns !== undefined) {
      if (!Array.isArray(args.columns) || !args.columns.length) return { error: 'columns must be a list of columns' };
      const named = columnKeys(mod, args.columns);
      if (named.error) return { error: `columns: ${named.error}` };
      return { columns: [...new Set([...named.keys, ...noted])].slice(0, 80) };
    }
    const keys = [...new Set(mod.fields.map(f => f.key))];
    const idColumns = mod.identityFields.length ? mod.identityFields : keys.filter(k => ID_LIKE.test(k));
    const filled = new Set();
    for (const id of ids) {
      const values = store.getRecord(id)?.values ?? {};
      for (const k of keys) if (!filled.has(k) && !isNone(values[k])) filled.add(k);
    }
    const filtered =
      args.filters && typeof args.filters === 'object' ? Object.keys(args.filters).map(k => columnOf(mod, k).key).filter(k => known.has(k)) : [];
    const first = [...idColumns.filter(k => filled.has(k)), ...filtered, ...noted];
    const rest = keys.filter(k => filled.has(k) && !first.includes(k));
    return { columns: [...new Set([...first, ...rest])].slice(0, Math.max(TABLE_COLUMNS, new Set(first).size)) };
  }

  /**
   * The assistant's notes, by row: { note, cells: field → text, highlight, marked: [fields], photo, line };
   * `skipped`: notes on rows not in the table or on columns the sheet does not have.
   * `photo`: the table's photo the row was read from (0 = the first, or its file name), `line` its line
   * there; `offPhoto`: rows whose photo is no file of the table.
   */
  function tableNotes(list, ids, mod, photos = []) {
    const rows = new Set(ids);
    const notes = {};
    const skipped = [];
    const offPhoto = [];
    const given = (Array.isArray(list) ? list : []).slice(0, 2000);
    // A note's row by its recordId or its ID in the sheet (W2B).
    const named = resolveRows(
      store,
      given.map(n => clip(n?.recordId ?? n?.id, 120)),
      { sheet: mod.id },
    ).ids;
    for (const [i, n] of given.entries()) {
      const id = named[i] ?? clip(n?.recordId ?? n?.id, 120);
      const text = typeof n?.text === 'string' ? clip(n.text.trim(), 500) : '';
      const field = typeof n?.field === 'string' && n.field ? (columnOf(mod, clip(n.field, 120)).key ?? null) : null;
      if (!rows.has(id) || (n?.field && !field)) {
        if (id) skipped.push(n?.field && rows.has(id) ? `${id} ${clip(n.field, 120)}` : id);
        continue;
      }
      const at = (notes[id] ??= {});
      // Where the row is on the notebook photos (a line alone: on the first).
      const photo =
        typeof n.photo === 'string' ? photos.findIndex(p => p.file === basename(n.photo.trim().replaceAll('\\', '/'))) : n.photo;
      if (Number.isInteger(photo) && photo >= 0) at.photo = photo;
      else if (n.photo !== undefined && n.photo !== null) offPhoto.push(id);
      if (Number.isInteger(n.line) && n.line > 0) at.line = n.line;
      if (field) {
        if (text) at.cells = { ...at.cells, [field]: text };
        if (n.highlight === true) at.marked = [...new Set([...(at.marked ?? []), field])];
      } else {
        if (text) at.note = at.note ? `${at.note} · ${text}` : text;
        if (n.highlight === true) at.highlight = true;
      }
      if (!Object.keys(at).length) delete notes[id];
    }
    return { notes, skipped: [...new Set(skipped)], offPhoto };
  }

  // ------------------------------------------------------------ racks deposited at the LBI (server/rack-deposit.mjs)
  /** A rack deposit's proposal: its page holds the deposit (racks, fields, links). */
  const depositPage = p => parse(p?.page_json ?? 'null');
  const isDeposit = p => !!depositPage(p)?.deposit;
  /** This chat's rack deposit still to apply (the person's), or the one named: theirs, or anyone's for those who edit proposals. */
  function depositOf(context, id = null) {
    if (id) {
      const p = context.person ? teamProposal(id, context.user) : ownProposal(id, context.user);
      return p && isDeposit(p) ? p : null;
    }
    const chat = context.t3 ? (chatOfCall(context)?.id ?? '') : '';
    return (
      db
        .prepare(
          "SELECT * FROM ai_proposals WHERE owner_id = ? AND thread_id = ? AND status = 'pending' AND json_extract(page_json, '$.deposit') IS NOT NULL AND coalesce(t3_thread, '') = ? ORDER BY created_at DESC LIMIT 1",
        )
        .get(owner(context.user), context.threadId, chat) ?? null
    );
  }
  /**
   * A deposit changed (`change(deposit)` edits its fields and racks, as given; { error } refuses) and saved as its
   * proposal: the grid worked out again (rackTools.state), the tube-locations rows drafted as propose_changes
   * drafts them, a revision of `found` (or a new proposal in this chat). Nothing the person edited in those rows
   * is lost (carryRows): their Tube_ID and Tube_location went into the rack (routeRowEdit) and come out of it again,
   * marked as theirs; their other columns are carried by the tube. by: 'ai' or 'person'. `change` may name the
   * tubes whose ID it changed (deposit.renamed: [[old, new]]) so their rows keep what was edited in them.
   */
  function saveDeposit(context, found, change, by = 'ai') {
    for (let tries = 1; ; tries++) {
      const page = depositPage(found) ?? {};
      const was = page.deposit ?? newDeposit(context.user);
      const deposit = { ...structuredClone(was), racks: (was.racks ?? []).map(rackInput) };
      for (const k of ['sheet', 'unset', 'protected', 'renamed']) delete deposit[k];
      const ownerId = found?.owner_id ?? owner(context.user);
      const bad = change(deposit, k => rackTools.wellsOf(deposit.racks[k], { id: ownerId }), was);
      if (bad?.error) return bad;
      const renamed = deposit.renamed ?? [];
      delete deposit.renamed;
      const state = rackTools.state(deposit, { id: ownerId });
      let changes = [];
      if (state.changes.length || state.newRows.length) {
        const read = assistantArgs({ changes: state.changes, newRows: state.newRows }, context.user);
        if (read.error) return read;
        const drafted = draftChanges(read.args, idsFor(), PROPOSAL_ROWS);
        if (drafted.error) return drafted;
        changes = drafted.changes;
      }
      changes = carryRows(changes, found ? (parse(found.changes_json) ?? []) : [], was, state.deposit, renamed, context.user);
      // The sheet the app's Google account cannot write: «Aplicar» would be refused (said, not hidden).
      if (depositLocked(state.sheet)) state.deposit.protected = true;
      // The files made before stay only while the racks' wells are as they were.
      const same = json((was.racks ?? []).map(r => [r.rack_id, r.wells])) === json(state.deposit.racks.map(r => [r.rack_id, r.wells]));
      const fieldsSame = ['responsable', 'ultracongelador'].every(f => was[f] === state.deposit[f]) && json((was.racks ?? []).map(r => RACK_FIELDS.map(f => r[f] ?? ''))) === json(state.deposit.racks.map(r => RACK_FIELDS.map(f => r[f] ?? '')));
      if (!same || !fieldsSame) {
        delete state.deposit.xlsx;
        delete state.deposit.drive;
      }
      const names = [...new Set(state.deposit.racks.flatMap(r => r.photos ?? []))];
      const shot = names.length ? photosOf(config.t3?.home, { photo: names.slice(0, 12) }, page.photos) : { photos: [] };
      if (!found) {
        const saved = saveProposal(changes, state.reason, context, [], null, shot.photos, { deposit: state.deposit }, by);
        return { proposal: saved.id, chat: saved.chat, state, changes };
      }
      const saved = saveRevision(found, changes, by, state.reason, null, {
        page_json: json({ ...page, ...(shot.photos.length ? { photos: shot.photos } : {}), deposit: state.deposit }),
      });
      if (saved === null) return { error: 'This deposit is no longer pending (applied or discarded): read the rack again for a new one.', status: 409 };
      if (saved !== false) return { proposal: found.id, chat: found.t3_thread, state, changes };
      found = anyProposal(found.id);
      if (tries >= 5) return { error: 'The deposit changed meanwhile: try again.', status: 409 };
    }
  }
  /**
   * The confirmed racks of a scan saved in the Escáner tab (server/scans.mjs) put into a rack deposit, as
   * rack_read_photos puts one read from photos: into `args.proposal`, else the chat's pending deposit (the tool), else,
   * for the person's button there (context.person: the proposal is theirs, not the assistant's), the pending deposit
   * this scan already made, so pressing it again makes no second one: its racks are then as the scan has them now
   * (putScanRacks). `args.expected_rev`: the revision the person looked at; with a later one saved, `stale` is that
   * scan and nothing is made. Returns saveDeposit's answer with `issues` and `created`.
   */
  function createDepositFromScan(context, args = {}) {
    if (!EDITORS.includes(context.user?.role)) return { error: 'Your role cannot propose edits', status: 403 };
    const scan = findScan(store, args.scan);
    if (!scan) return { error: NO_SCAN, status: 404 };
    if (isStale(scan, args.expected_rev)) return { error: 'The scan changed on another device: read it again.', status: 409, stale: scan };
    const { racks, issues, blocked } = scanRacks(scan);
    if (blocked || !racks.length) {
      const m = blocked ?? msg('Este escaneo no tiene ningún rack con la orientación confirmada');
      return { error: m.text, errorMsg: m.msg, status: 409, issues };
    }
    let found = null;
    if (args.proposal) {
      found = depositOf(context, args.proposal);
      if (!found) return { error: 'Not a rack deposit of this person.', status: 404 };
    } else if (!context.person) found = depositOf(context);
    else
      found =
        db
          .prepare("SELECT * FROM ai_proposals WHERE owner_id = ? AND thread_id = ? AND status = 'pending' AND json_extract(page_json, '$.deposit') IS NOT NULL ORDER BY created_at DESC")
          .all(owner(context.user), context.threadId)
          .find(p => depositPage(p).deposit.racks?.some(r => r.scan?.id === scan.id)) ?? null;
    if (found && found.status !== 'pending') return { error: 'La propuesta ya no está pendiente.', status: 409 };
    // The deposit reads its readings as its owner's, who may be a teammate.
    const entries = racks.map(r => r.entry(saveReading(config, found?.owner_id ?? owner(context.user), r.reading)));
    let put = null;
    const saved = saveDeposit(
      context,
      found,
      d => {
        put = putScanRacks(d.racks, scan, entries);
        if (put.racks.length > 20) return { error: 'A deposit holds at most 20 racks: apply this one first.', status: 409 };
        d.racks = put.racks;
        return editDeposit(d, { responsable: args.responsable, ultracongelador: args.ultracongelador, batch: args.batch });
      },
      context.person ? 'person' : 'ai',
    );
    if (saved.error) return saved;
    for (const r of racks.filter(x => put.again.includes(x.section)))
      issues.push(scanIssue(r.section, msg('{rack} ya estaba en la propuesta: tiene ahora los tubos y los datos del escaneo, con los cambios hechos en la tabla', { rack: r.reading.rack_id ?? `Rack ${r.section + 1}` })));
    for (const r of put.gone) issues.push(scanIssue(r.scan.section, msg('{rack} ya no está en el escaneo: se quitó de la propuesta', { rack: r.rack_id ?? `Rack ${r.scan.section + 1}` })));
    return { ...saved, created: !found, issues: [...issues, ...depositIssues(saved.state.deposit, scan)], scan };
  }
  /**
   * The rows a deposit drafted again, with what was edited in the rows before (`old`, drafted from `wasShown`):
   * a new row keeps its key (clientId), and the columns the rack does not decide keep the person's (and the
   * assistant's) values by the tube (`renamed` [[old, new]]: a tube whose ID was edited), kept on the deposit too
   * (`row_edits`) so a tube whose row is gone for a while (its rack waiting on a problem) gets them back. The wells
   * the person set in the rows show as their edits (a conflict keeps their well in the row, said in its note). Rows
   * the person added that stand for no well of the rack stay as they were.
   */
  function carryRows(rows, old, wasShown, shown, renamed, user) {
    const who = clip(user?.displayName || user?.username || owner(user), 80);
    const kept = [];
    const tubeEdits = { ...(shown.row_edits ?? {}) };
    const firstRow = new Map();
    for (const row of old) {
      const at = rowWell(wasShown, row);
      if (!at) {
        if (!row.applied) kept.push(row);
        continue;
      }
      if (row.create && row.clientId) firstRow.set(at.tube, row.clientId);
      const fields = {};
      for (const field of new Set([...Object.keys(row.personEdits ?? {}), ...Object.keys(row.aiEdits ?? {})])) {
        if (RACK_ROW_FIELDS.includes(field)) continue;
        fields[field] = {
          ...(field in row.values ? { value: row.values[field] } : {}),
          ...(row.personEdits?.[field] ? { person: row.personEdits[field] } : {}),
          ...(row.aiEdits?.[field] ? { ai: row.aiEdits[field] } : {}),
        };
      }
      if (Object.keys(fields).length) tubeEdits[at.tube] = fields;
      else delete tubeEdits[at.tube];
    }
    for (const [from, to] of renamed) {
      if (firstRow.has(from)) firstRow.set(to, firstRow.get(from));
      if (tubeEdits[from]) tubeEdits[to] = tubeEdits[from];
      delete tubeEdits[from];
    }
    if (Object.keys(tubeEdits).length) shown.row_edits = tubeEdits;
    else delete shown.row_edits;
    const edits = new Map();
    for (const r of shown.racks ?? []) for (const e of r.edits ?? []) edits.set(`${e.tube}\u0000${e.field}`, e);
    const out = rows.map(row => {
      const at = rowWell(shown, row);
      if (!at) return row;
      const was = old.find(o => rowWell(wasShown, o)?.tube === at.tube);
      const next = { ...row, values: { ...row.values } };
      const marks = {};
      const aiEdits = {};
      if (row.create && firstRow.has(at.tube)) next.clientId = firstRow.get(at.tube);
      for (const [field, e] of Object.entries(tubeEdits[at.tube] ?? {})) {
        if ('value' in e) next.values[field] = e.value;
        else delete next.values[field];
        if (e.person) marks[field] = e.person;
        if (e.ai) aiEdits[field] = e.ai;
      }
      for (const field of ['Tube_ID', 'Tube_location']) {
        const e = edits.get(`${at.tube}\u0000${field}`);
        if (!e) continue;
        const had = was?.personEdits?.[field];
        marks[field] = { ai: e.ai ?? null, by: had?.by ?? who, at: had?.at ?? now() };
        if (e.conflict) {
          next.values.Tube_location = e.value;
          const m = msg('{to} ya tiene otro tubo en la cuadrícula del rack: resuélvelo allí (este tubo sigue en {from})', { to: e.value, from: e.ai });
          next.rackWarnings = { Tube_location: { label: 'Conflicto', text: m.text, msg: m.msg } };
        }
      }
      if (Object.keys(marks).length) next.personEdits = marks;
      if (Object.keys(aiEdits).length) next.aiEdits = aiEdits;
      return next;
    });
    return [...out, ...kept];
  }
  /**
   * The tube-locations changes .xlsx for the chat (depositChanges), once every rack is complete: { changes_download,
   * changes_rows } or, while not, nothing (`ask` says what is missing).
   */
  function changesForChat(proposalId, user) {
    const found = anyProposal(proposalId);
    if (!found || found.status !== 'pending') return {};
    const made = depositChanges(found, user);
    return made.error ? {} : { changes_download: made.markdown, changes_rows: made.rows };
  }
  /** What the assistant hears of a deposit: its link, each rack's state, what to ask the person. */
  function depositAnswer(saved, context) {
    if (saved.error) return saved;
    const d = saved.state.deposit;
    const locked = depositLocked(d.sheet);
    const changes = changesForChat(saved.proposal, context?.user);
    const ask = [];
    if (d.responsable_default && d.responsable) ask.push(`responsable: «${d.responsable}» (the person signed in) unless they say otherwise`);
    for (const f of d.unset) if (!f.startsWith('responsable (')) ask.push(f);
    for (const [k, r] of d.racks.entries()) {
      const name = r.rack_id ?? `rack ${k + 1}`;
      if (r.assumed) ask.push(`${name}: confirm the rack code sits beside ${r.code_beside} (seen from above; else it is ${r.code_options.find(w => w !== r.code_beside)})`);
      if (r.unset.length) ask.push(`${name}: ${r.unset.join(', ')}`);
      if (r.missing.length) ask.push(`${name}: no tube for ${r.missing.join(', ')} (another photo, the side label's ID, or empty)`);
      for (const p of r.problems) ask.push(`${name}: ${p}`);
      for (const c of r.conflicts ?? []) ask.push(`${name}: ${c.tube} was moved to ${c.to} in the table, but ${c.other} is there: swap them or keep them as the photos have them (resolve)`);
    }
    return {
      proposalId: saved.proposal,
      ...proposalLink(saved.proposal, saved.chat),
      rows: saved.changes.length,
      status: locked
        ? 'waiting for the person: the changes .xlsx pasted into the sheet by someone with access, then «Aplicado a mano»'
        : 'waiting for the person to confirm («Aplicar»)',
      responsable: d.responsable,
      ultracongelador: d.ultracongelador,
      racks: d.racks.map(r => ({
        rack: r.rack_id,
        code_beside: r.code_beside,
        code_options: r.code_options,
        assumed: r.assumed,
        checked_by_ids: r.checked_by_ids,
        tubes: r.counts,
        estanteria: r.estanteria ?? null,
        fila_de_rack: r.fila_de_rack ?? null,
        caja: r.caja ?? null,
        ...(r.need_rows.length ? { need_rows: r.need_rows } : {}),
        ...(r.elsewhere.length ? { elsewhere: r.elsewhere } : {}),
        ...(r.duplicates.length ? { duplicates: r.duplicates } : {}),
        ...(r.conflicts?.length ? { conflicts: r.conflicts } : {}),
      })),
      ...(ask.length ? { ask } : {}),
      ...(locked
        ? {
            protected: `The app's Google account has no edit access to ${d.sheet}, so «Aplicar» is not offered: the changes go by hand. ${
              changes.changes_download
                ? 'Give the person `changes_download` (an .xlsx of the new rows and the changed ones, with instructions) as it is; someone with access pastes it, then presses «Aplicado a mano» in «Cambios propuestos».'
                : 'Once every rack is complete (`ask` empty of wells and conflicts), the answer has `changes_download` to give them; there is no file yet.'
            } The deposit sheet (Anexo1 .xlsx) works too.`,
          }
        : {}),
      ...changes,
      ...(d.xlsx ? { download: d.xlsx.markdown } : {}),
      ...(d.drive ? { drive: d.drive.markdown } : {}),
    };
  }
  /** A rack of the deposit by its code or its number from 1. */
  const rackAt = (deposit, which) => {
    const code = String(which ?? '').trim().toUpperCase();
    const n = /^\d{1,2}$/.test(code) ? Number(code) - 1 : -1;
    return n >= 0 && n < deposit.racks.length ? n : deposit.racks.findIndex(r => String(r.rack_id ?? '').toUpperCase() === code);
  };
  const FIELD_LIMIT = 80;
  /**
   * rack_deposit's changes (and the sidebar's): the deposit's fields, and per rack its fields, wells filled or
   * said empty (or no longer: `not_empty`), the corner of its code, its code when not read, or its removal; a tube
   * moved (`move`, routed as a row's Tube_location is), a conflict resolved (`resolve`), rows taken out of the
   * proposal or brought back (`leave_out`, `restore`, by tube; at the top or per rack). `wellsOf(k)`: rack k's
   * wells now; `shown`: the deposit as it was shown (its corners).
   * Edits `deposit`; { error } refuses.
   */
  function editDeposit(deposit, args, wellsOf, shown = null) {
    const tubes = list => (Array.isArray(list) ? list.slice(0, 200).map(t => String(t ?? '').trim().toUpperCase()).filter(Boolean) : []);
    const leaveOut = (out, back) => {
      if (out === undefined && back === undefined) return;
      const left = new Set([...(deposit.left_out ?? []), ...tubes(out)]);
      for (const t of tubes(back)) left.delete(t);
      deposit.left_out = [...left];
    };
    leaveOut(args.leave_out, args.restore);
    for (const f of ['responsable', 'ultracongelador', 'batch'])
      if (typeof args[f] === 'string') {
        deposit[f] = clip(args[f].trim(), FIELD_LIMIT);
        if (f === 'responsable') deposit.responsable_default = false;
      }
    const racks = Array.isArray(args.racks) ? args.racks.slice(0, 20) : [];
    const removed = [];
    for (const r of racks) {
      const at = rackAt(deposit, r?.rack);
      if (at < 0) return { error: `No rack ${clip(r?.rack, 30)} in this deposit: ${deposit.racks.map(x => x.rack_id ?? '?').join(', ') || 'none yet'}.` };
      const entry = deposit.racks[at];
      if (r.remove) {
        removed.push(at);
        continue;
      }
      for (const f of RACK_FIELDS) if (typeof r[f] === 'string' || typeof r[f] === 'number') entry[f] = clip(String(r[f]).trim(), FIELD_LIMIT);
      leaveOut(r.leave_out, r.restore);
      if (r.code_beside !== undefined && r.code_beside !== null) {
        if (!['A1', 'A12', 'H1', 'H12'].includes(r.code_beside)) return { error: 'code_beside: a corner well (one of the rack\'s code_options).' };
        // The rack turned: the wells the person set in its rows turn with its tubes (the other mirror of the photos).
        const was = shown?.racks?.find(x => x.reading === entry.reading)?.code_beside;
        if (was && was !== r.code_beside) turnWells(entry);
        entry.code_beside = r.code_beside;
        entry.confirmed = true;
      }
      if (r.confirmed === true) entry.confirmed = true;
      if (typeof r.rack_id === 'string') entry.rack_id = clip(r.rack_id.trim().toUpperCase(), 20) || undefined;
      if (r.fill && typeof r.fill === 'object') {
        const fill = { ...(entry.fill ?? {}) };
        for (const [w, id] of Object.entries(r.fill)) {
          const well = wellName(w);
          if (!well) return { error: `fill: ${clip(w, 10)} is not a well (A1..H12).` };
          if (id === null || id === '') delete fill[well];
          else fill[well] = clip(String(id).trim().toUpperCase(), 20);
          entry.empty = (entry.empty ?? []).filter(e => wellName(e) !== well);
          // The grid's word on the well goes over what a row set there.
          if (entry.set) delete entry.set[well];
        }
        entry.fill = fill;
      }
      if (Array.isArray(r.empty)) {
        const wells = r.empty.map(wellName).filter(Boolean);
        entry.empty = [...new Set([...(entry.empty ?? []), ...wells])];
        for (const w of wells) {
          delete entry.fill?.[w];
          delete entry.set?.[w];
        }
      }
      if (Array.isArray(r.not_empty)) {
        const wells = r.not_empty.map(wellName);
        entry.empty = (entry.empty ?? []).filter(e => !wells.includes(wellName(e)));
      }
      if (r.move && typeof r.move === 'object') {
        for (const [a, b] of Object.entries(r.move).slice(0, 96)) {
          const from = wellName(a);
          const tube = from && wellsOf?.(at)?.get(from);
          if (!tube) return { error: `move: no tube in ${clip(a, 10)} of ${entry.rack_id ?? `rack ${at + 1}`}.` };
          const routed = routeRowEdit(deposit, { rack: at, well: from, tube }, 'Tube_location', b, wellsOf);
          if (routed.error) return { error: `move: ${routed.error.text}` };
        }
      }
      for (const c of Array.isArray(r.resolve) ? r.resolve.slice(0, 96) : []) {
        const well = wellName(c?.well);
        const move = (entry.moves ?? []).find(m => wellName(m.to) === well || wellName(m.from) === well);
        if (!move) return { error: `resolve: no conflict at ${clip(c?.well, 10)}.` };
        entry.moves = entry.moves.filter(m => m !== move);
        if (c.how === 'swap') {
          const other = wellsOf?.(at)?.get(wellName(move.to));
          entry.set = { ...(entry.set ?? {}), [wellName(move.to)]: move.tube, ...(other ? { [wellName(move.from)]: other } : { [wellName(move.from)]: null }) };
        } else if (c.how !== 'keep') return { error: 'resolve: how is swap or keep.' };
      }
    }
    deposit.racks = deposit.racks.filter((_, k) => !removed.includes(k));
    return null;
  }
  /**
   * The person's cells and removed rows of a deposit's table (POST …/edit), the rack's own first: Tube_ID and
   * Tube_location go into its grid (routeRowEdit) and the rows are drafted again from it, Rack_ID and Sort are
   * refused (said in the person's language, the value kept), a row taken out stays out (left_out, by its tube).
   * Returns the cells and removals left for the usual edit, the refused cells, and the proposal as saved.
   */
  function depositRowEdits(found, user, cells, remove) {
    const shown = depositPage(found).deposit;
    const byKey = new Map((parse(found.changes_json) ?? []).map(r => [rowKey(r), r]));
    const routed = [];
    const rest = [];
    const rejected = [];
    const leave = [];
    const restRemove = [];
    const refuse = (row, field, m) => rejected.push({ key: rowKey(row), label: row.label, sheet: row.sheet, field, message: m.text, messageMsg: m.msg });
    for (const c of cells) {
      const row = byKey.get(c.key);
      const at = row && RACK_ROW_FIELDS.includes(c.field) ? rowWell(shown, row) : null;
      if (!at) rest.push(c);
      else if (c.field === 'Rack_ID' || c.field === 'Sort') refuse(row, c.field, routeRowEdit({ racks: [] }, at, c.field, null, () => null).error);
      else if (c.use) refuse(row, c.field, msg('{field} sigue a la cuadrícula del rack: escribe el valor o cámbialo en la cuadrícula', { field: c.field }));
      else routed.push({ c, row, at });
    }
    for (const key of remove) {
      const row = byKey.get(key);
      const at = row ? rowWell(shown, row) : null;
      if (at) leave.push(at.tube);
      else restRemove.push(key);
    }
    if (!routed.length && !leave.length) return { cells: rest, remove: restRemove, rejected };
    let refused = [];
    const saved = saveDeposit(
      { user, person: true, threadId: found.thread_id, proposals: [] },
      found,
      (d, wellsOf) => {
        refused = [];
        d.renamed = [];
        for (const { c, row, at } of routed) {
          const out = routeRowEdit(d, at, c.field, c.value, wellsOf);
          if (out.error) refused.push([row, c.field, out.error]);
          else if (out.renamed) d.renamed.push(out.renamed);
        }
        if (leave.length) d.left_out = [...new Set([...(d.left_out ?? []), ...leave])];
        return null;
      },
      'person',
    );
    if (saved.error) return saved;
    for (const r of refused) refuse(...r);
    const fresh = teamProposal(found.id, user);
    // A row whose tube ID was edited may come back under another key (an existing row becomes a new one): the
    // other cells sent for it in the same save follow it.
    const now = parse(fresh.changes_json) ?? [];
    const freshShown = depositPage(fresh).deposit;
    const moved = new Map();
    for (const { c, row, at } of routed) {
      if (c.field !== 'Tube_ID' || refused.some(r => r[0] === row && r[1] === 'Tube_ID')) continue;
      const tube = String(c.value ?? '').trim().toUpperCase();
      const next = now.find(r => rowWell(freshShown, r)?.tube === tube);
      if (next && rowKey(next) !== rowKey(row)) moved.set(rowKey(row), rowKey(next));
      void at;
    }
    return { cells: rest.map(c => (moved.has(c.key) ? { ...c, key: moved.get(c.key) } : c)), remove: restRemove, rejected, proposal: fresh };
  }
  /** The deposit as the Anexo1 .xlsx (`drive`: and its copy on Drive), the links kept on the proposal. */
  async function depositFiles(found, user, { drive = false } = {}) {
    const made = rackTools.depositReport(depositPage(found).deposit, user);
    if (made.error) return made;
    const at = now();
    const xlsx = { file: made.file, download: made.download, markdown: made.markdown, at };
    const copy = drive ? await rackTools.copyToDrive(made.token, made.file, user) : null;
    const fresh = depositPage(anyProposal(found.id));
    const kept = { ...fresh.deposit, xlsx, ...(copy && !copy.error ? { drive: { file: copy.file, link: copy.link, markdown: copy.markdown, at } } : {}) };
    db.prepare('UPDATE ai_proposals SET page_json = ?, revision = revision + 1, updated_at = ? WHERE id = ?').run(json({ ...fresh, deposit: kept }), at, found.id);
    changed(found.owner_id);
    const { token, ...out } = made;
    return { ...out, ...(copy ? { drive: copy } : {}) };
  }
  /** A sheet's column letter (0 → A, 26 → AA). */
  const colLetter = n => (n < 26 ? String.fromCharCode(65 + n) : colLetter(Math.floor(n / 26) - 1) + String.fromCharCode(65 + (n % 26)));
  /**
   * Whether the app's Google account cannot write the deposit's sheet: its protected ranges as the last sync noted
   * them (Google's requestingUserCanEdit, read with every sync and kept in settings: protectedFields), so access given
   * later shows with the next sync. Drive's capabilities.canEdit would say yes: the workbook is editable, the tab is not.
   */
  const depositLocked = sheet => {
    if (!sheet) return false;
    const locked = protectedFields(db, sheet, nextFreeRow(sheet), sheetColumns(sheet));
    return locked.has('Tube_ID') || locked.has('Rack_ID') || locked.has('Tube_location');
  };
  /** A deposit's rows its changes file pastes: the tube sheet's, not written by the app, not context. */
  const pasteRows = (found, sheet) => (parse(found.changes_json) ?? []).filter(c => !c.context && !c.applied && c.sheet === sheet);
  /**
   * What a changes file stands for: the proposal's own rows (new rows' values, changed rows' record and new values),
   * not the sheet's state, so rows pasted since (and the sync reading them) do not make the file look stale.
   */
  const rowsKey = rows =>
    createHash('sha256')
      .update(json(rows.map(c => (c.create ? ['new', c.values ?? {}] : ['row', c.recordId, c.values ?? {}]))))
      .digest('hex')
      .slice(0, 16);
  /**
   * A deposit's tube-locations rows as an .xlsx to paste by hand (rack-tools changesSheets): its new rows in the
   * sheet's column order from A (formula columns at the end left to the sheet), the rows it changes with their row,
   * old and new values, and «Léeme». Made from the proposal's rows as they are (the person's edits included), against
   * the sheet as last read: new rows already there (same rack and well: pasted before) and cells already holding the
   * new value are left out, and Sort goes on from the sheet's largest and the other pending deposits' (two deposits
   * pasted one after the other do not share numbers). { error, problems } while a rack has a well nobody said, a
   * conflict or a problem (the deposit sheet's rule), or when nothing is left to paste.
   */
  function changesInput(found, user) {
    const deposit = depositPage(found)?.deposit;
    if (!deposit) return { error: 'Not a rack deposit.' };
    const problems = changesProblems(deposit);
    if (problems.length) return { error: 'Not made yet.', problems };
    const sheet = deposit.sheet ?? null;
    const rows = sheet ? pasteRows(found, sheet) : [];
    if (!rows.length) return { error: 'This deposit changes nothing in the tube-locations sheet.', problems: [] };
    // The sheet's columns as its header has them (the last sync's layout, else the workbook's profile), from A.
    const at = new Map([...sheetColumns(sheet)].map(([key, column]) => [column, key]));
    // Its formula columns: those most of the sheet's rows with formulas have (on production Genus … FILTER, in rows up
    // to 11,580 only; a column with a stray formula or two, as Export_permit, is not one).
    const counts = db
      .prepare("SELECT j.key k, count(*) n FROM records r, json_each(r.formulas_json) j WHERE r.sheet = ? AND r.missing = 0 AND r.row_num < 2000000000 GROUP BY j.key")
      .all(sheet);
    const most = Math.max(0, ...counts.map(c => c.n));
    const formulas = new Set(counts.filter(c => c.n * 2 >= most).map(c => c.k));
    const columns = Array.from({ length: Math.max(-1, ...at.keys()) + 1 }, (_, k) => ({ key: at.get(k) ?? '', letter: colLetter(k), formula: formulas.has(at.get(k)) || !at.has(k) }));
    while (columns.length && columns.at(-1).formula) columns.pop();
    const left = [...at].filter(([k, key]) => k >= columns.length && key).sort((a, b) => a[0] - b[0]);
    // New rows the sheet has already (pasted before: the same tube on the same rack and well) stay out of the file.
    const tubeText = v => String(v ?? '').trim().toUpperCase();
    const creates = rows.filter(c => c.create);
    const inSheet = new Map(
      db
        .prepare(
          "SELECT values_json FROM records WHERE sheet = ? AND missing = 0 AND upper(trim(json_extract(values_json, '$.Tube_ID'))) IN (SELECT value FROM json_each(?))",
        )
        .all(sheet, json(creates.map(c => tubeText(c.values?.Tube_ID))))
        .map(r => parse(r.values_json) ?? {})
        .map(v => [tubeText(v.Tube_ID), v]),
    );
    const there = c => {
      const v = inSheet.get(tubeText(c.values?.Tube_ID));
      return !!v && tubeText(v.Rack_ID) === tubeText(c.values?.Rack_ID) && wellName(v.Tube_location) === wellName(c.values?.Tube_location);
    };
    const already = creates.filter(there).length;
    // Sort numbered when the file is made: after the sheet's largest, leaving room for the new rows of the deposits
    // still pending that were made before this one (pasted first, or by «Aplicar»): a gap at worst, never a repeat.
    const earlier = db
      .prepare(
        "SELECT changes_json FROM ai_proposals WHERE status = 'pending' AND id != ? AND (created_at < ? OR (created_at = ? AND id < ?)) AND json_extract(page_json, '$.deposit') IS NOT NULL",
      )
      .all(found.id, found.created_at, found.created_at, found.id)
      .flatMap(o => parse(o.changes_json) ?? [])
      .filter(c => c.create && !c.applied && c.sheet === sheet).length;
    const sheetSort = Number(db.prepare("SELECT max(CAST(json_extract(values_json, '$.Sort') AS INTEGER)) n FROM records WHERE sheet = ? AND missing = 0").get(sheet).n) || 0;
    let sort = sheetSort + earlier;
    const numbered = at.size && [...at.values()].includes('Sort');
    const added = creates.filter(c => !there(c)).map(c => ({ ...(c.values ?? {}), ...(numbered ? { Sort: ++sort } : {}) }));
    const moved = [];
    for (const c of rows.filter(r => !r.create)) {
      const record = store.getRecord(c.recordId);
      const cells = Object.entries(c.values ?? {})
        .filter(([key, value]) => String(record?.values?.[key] ?? '').trim() !== String(value ?? '').trim())
        .map(([key, value]) => ({ key, letter: colLetter(sheetColumns(sheet).get(key) ?? 0), was: record?.values?.[key] ?? '', now: value }));
      if (cells.length) moved.push({ tube: String(record?.values?.Tube_ID ?? c.label ?? ''), row: record && !record.missing ? record.row : null, cells, current: record?.values ?? {} });
    }
    const key = rowsKey(rows);
    if (!added.length && !moved.length) return { error: 'Every row of this deposit is in the tube-locations sheet already.', problems: [], key, done: true };
    const codes = deposit.racks.map(r => r.rack_id).filter(Boolean);
    const who = clip(user?.displayName || user?.display_name || user?.username || personName(user?.id), 80);
    const first = nextFreeRow(sheet);
    const sorts = added.map(v => Number(v.Sort)).filter(Number.isFinite);
    const span = (a, b) => (a === b ? a : `${a}–${b}`);
    // In fill order (A1, B1 … H1, A2 …), with the well each is in.
    const order = well => (/^([A-H])(\d{1,2})$/.test(well) ? (Number(well.slice(1)) - 1) * 8 + 'ABCDEFGH'.indexOf(well[0]) : 999);
    const need = deposit.racks.flatMap(r => {
      const wellOf = new Map(Object.entries(r.wells ?? {}).filter(([, w]) => w.t).map(([well, w]) => [w.t, well]));
      return (r.need_rows ?? []).map(t => [order(wellOf.get(t) ?? ''), `${t} (${r.rack_id ?? '?'} ${wellOf.get(t) ?? '—'})`]).sort((a, b) => a[0] - b[0]).map(x => x[1]);
    });
    const elsewhere = deposit.racks.flatMap(r => (r.elsewhere ?? []).map(e => `${e.tube} (${r.rack_id ?? '?'} ${e.well ?? '—'})`));
    const duplicates = [...new Set(deposit.racks.flatMap(r => r.duplicates ?? []))];
    const readme = [
      { title: `Cambios para la hoja ${sheet}` },
      `${codes.length === 1 ? 'Rack' : 'Racks'}: ${codes.join(', ')}`,
      `Fecha: ${new Intl.DateTimeFormat('es-EC', { dateStyle: 'short', timeStyle: 'short', timeZone: 'America/Guayaquil' }).format(new Date())} (hora de Ecuador)`,
      `Hecho por: ${who}${deposit.responsable ? ` · responsable del depósito: ${deposit.responsable}` : ''}`,
      `Propuesta en la app: ${proposalLink(found.id).link}`,
      '',
      { title: 'Cómo pegarlo' },
      added.length
        ? `1. «Filas nuevas»: ${added.length} ${added.length === 1 ? 'fila' : 'filas'}. Copia sus filas desde la 2 (sin la cabecera) y pégalas como solo valores (Ctrl+Shift+V en Google Sheets) en la columna A de la primera fila vacía de ${sheet} (la ${first}, según la última lectura de la app). Las columnas van en el orden de la hoja: ${columns[0]?.letter}–${columns.at(-1)?.letter} (${columns[0]?.key} … ${columns.at(-1)?.key}).${sorts.length ? ` Sort sigue la numeración (${span(Math.min(...sorts), Math.max(...sorts))}): comprueba que empieza justo después del Sort de la última fila de la hoja; si alguien añadió filas después, sigue tú la numeración.` : ''}`
        : '1. «Filas nuevas»: ninguna.',
      ...(already ? [`   ${already} ${already === 1 ? 'fila nueva de esta propuesta ya está' : 'filas nuevas de esta propuesta ya están'} en la hoja (el mismo tubo en el mismo rack y pocillo): no van en el archivo.`] : []),
      ...(left.length ? [`   Las columnas ${left[0][0] === left.at(-1)[0] ? colLetter(left[0][0]) : `${colLetter(left[0][0])}–${colLetter(left.at(-1)[0])}`} (${left.map(([, k]) => k).join(', ')}) son fórmulas: cópialas hacia abajo desde la fila de encima, no se escriben a mano.`] : []),
      ...(columns.some(c => c.formula) ? [`   Las columnas ${columns.filter(c => c.formula).map(c => c.letter).join(', ')} quedan vacías en el archivo (fórmulas o sin nombre): al pegar, no las borres en la hoja.`] : []),
      moved.length
        ? `2. «Filas cambiadas»: ${moved.length} ${moved.length === 1 ? 'tubo ya en la hoja que cambia' : 'tubos ya en la hoja que cambian'} de rack o de pocillo. En cada uno, ve a su fila («Fila en la hoja»), comprueba que el Tube_ID coincide y escribe el valor nuevo (en ámbar) en la columna indicada.`
        : '2. «Filas cambiadas»: ninguna.',
      '3. Después, en la app (Asistente › «Cambios propuestos»), pulsa «Aplicado a mano» en esta propuesta: sale de la lista de pendientes. La app no escribe nada en la hoja.',
      '',
      { title: 'Tubos que necesitan sus filas en otras hojas' },
      ...(need.length
        ? [`${need.length} ${need.length === 1 ? 'tubo no está' : 'tubos no están'} en ninguna hoja de muestras del libro (colecta, insectario…; la de tubos aparte): necesitan sus filas allí, con su CAM y su tejido. La app no las inventa.`, need.join(', ')]
        : ['Ninguno: todos los tubos están en alguna hoja de muestras del libro.']),
      ...(elsewhere.length ? ['', { title: 'Filas que la hoja pone en estos racks y las fotos no muestran ahí' }, 'No se tocan; revísalas:', elsewhere.join(', ')] : []),
      ...(duplicates.length ? ['', { title: 'Tubos con dos filas en la hoja' }, 'No se cambian; revísalos:', duplicates.join(', ')] : []),
    ];
    // The file itself: the same rows against the same sheet give the same file again (the date and who aside).
    const input = { columns, added, changed: moved, readme };
    const fileKey = createHash('sha256')
      .update(json({ ...input, readme: readme.filter(l => typeof l !== 'string' || !/^(Fecha|Hecho por): /.test(l)) }))
      .digest('hex')
      .slice(0, 16);
    return { input, key, fileKey, codes, who, deposit };
  }
  /** The changes .xlsx made (or the same one again), kept on the deposit as `changes_xlsx`: { file, download, markdown, rows } or { error }. */
  function depositChanges(found, user) {
    const built = changesInput(found, user);
    if (built.error) return built;
    const { input, key, fileKey, codes, who, deposit } = built;
    const rows = { new: input.added.length, changed: input.changed.length };
    const kept = deposit.changes_xlsx;
    if (kept?.file_key === fileKey && kept.by_id === user?.id && rackTools.keptFile(kept.download, user))
      return { file: kept.file, download: kept.download, markdown: kept.markdown, rows };
    const made = rackTools.changesReport(input, user, codes);
    if (made.error) return made;
    const when = now();
    const fresh = depositPage(anyProposal(found.id));
    const entry = { file: made.file, download: made.download, markdown: made.markdown, at: when, key, file_key: fileKey, by: who, by_id: user?.id ?? null };
    db.prepare('UPDATE ai_proposals SET page_json = ?, revision = revision + 1, updated_at = ? WHERE id = ?').run(json({ ...fresh, deposit: { ...fresh.deposit, changes_xlsx: entry } }), when, found.id);
    changed(found.owner_id);
    return { file: made.file, download: made.download, markdown: made.markdown, rows };
  }
  /**
   * A deposit pasted into the sheet by hand (from its changes .xlsx): out of the pending list, closed, with who and
   * when on the deposit (`manual`). Only while the app cannot edit the sheet (else «Aplicar»), once a file of the
   * proposal's rows as they are now was made, and with nothing left to resolve on its racks. Nothing is written to
   * the sheet; the next sync reads the rows pasted.
   */
  function depositByHand(found, user) {
    const deposit = depositPage(found)?.deposit;
    if (!deposit) return { error: 'Not a rack deposit.', status: 404 };
    if (!depositLocked(deposit.sheet)) return { error: 'La app puede escribir en esta hoja: usa «Aplicar».', status: 409 };
    if (!deposit.changes_xlsx) return { error: 'Descarga primero los cambios (.xlsx) y pégalos en la hoja.', status: 409 };
    if (changesProblems(deposit).length) return { error: 'Algo de los racks está por resolver (mira la cuadrícula): resuélvelo y descarga los cambios de nuevo.', status: 409 };
    // The rows changed since the file was made: what was pasted is not what the proposal says now.
    if (rowsKey(pasteRows(found, deposit.sheet)) !== deposit.changes_xlsx.key)
      return { error: 'Los cambios propuestos cambiaron después de la descarga: descárgalos de nuevo y pega esa versión.', status: 409 };
    const at = now();
    const manual = { by: clip(user?.displayName || user?.display_name || user?.username || personName(user?.id), 80), by_id: user?.id ?? null, at, file: deposit.changes_xlsx.file };
    const page = depositPage(found);
    const done = db
      .prepare("UPDATE ai_proposals SET status = 'closed', page_json = ?, revision = revision + 1, updated_at = ?, last_by = 'person' WHERE id = ? AND status = 'pending'")
      .run(json({ ...page, deposit: { ...page.deposit, manual } }), at, found.id);
    if (!done.changes) return { error: 'La propuesta ya no está pendiente.', status: 409 };
    changed(found.owner_id);
    return { manual };
  }

  // ------------------------------------------------------------ Photo_links from Drive (sync_photo_links)
  /*
   * A reading of the photo folders is a card of Cambios propuestos too: a row of ai_proposals with
   * `sync_json` (what the reading found: server/photo-links-tool.mjs cardOf) and no changes of its
   * own. 'pending' until someone applies it (the chat, or the card's «Aplicar»), 'applying' while its
   * rows are written (`progress` in the card), then 'applied'. The rows themselves stay with the tool,
   * for half an hour: an older card is read again (`stale`).
   */
  const isSync = proposal => !!proposal?.sync_json;
  /** A Drive file's ID in its link (…/d/<id>/view). */
  const fileOfUrl = url => /\/d\/([\w-]{20,})/.exec(String(url ?? ''))?.[1] ?? '';
  const SYNC_TITLE = 'Photo_links ← Google Drive';
  /**
   * Keeps a reading's card: the chat's card still to review is read again in place (`id`: that card, from its
   * own button). A plan of changes to the files (organize_photos, `card.type` 'files') is always a card of its own.
   */
  function showSync({ id: replace, card, title = SYNC_TITLE }, context) {
    const at = now();
    const chat = context?.t3 ? chatOfCall(context) : null;
    const old = replace
      ? anyProposal(replace)
      : context && card.type !== 'files'
        ? db
            .prepare(
              "SELECT * FROM ai_proposals WHERE owner_id = ? AND thread_id = ? AND sync_json IS NOT NULL AND json_extract(sync_json, '$.type') IS NULL AND status = 'pending' AND coalesce(t3_thread, '') = ? ORDER BY created_at DESC LIMIT 1",
            )
            .get(owner(context.user), context.threadId, chat?.id ?? '')
        : null;
    if (old) {
      // Nothing left to write: the card leaves the list.
      db.prepare('UPDATE ai_proposals SET sync_json = ?, status = ?, revision = revision + 1, updated_at = ?, last_by = ? WHERE id = ?').run(
        json(card),
        card.total ? 'pending' : 'discarded',
        at,
        context && !context.person ? 'ai' : 'person',
        old.id,
      );
      changed(old.owner_id);
      return { id: old.id, ...(card.total ? proposalLink(old.id, old.t3_thread) : {}) };
    }
    const id = randomUUID();
    if (!context || !card.total) return { id };
    db.prepare(
      `INSERT INTO ai_proposals (id,thread_id,owner_id,changes_json,reason,status,created_at,updated_at,last_by,
       t3_thread,t3_title,t3_tool_use,sync_json) VALUES (?,?,?,'[]',?,'pending',?,?,?,?,?,?,?)`,
    ).run(id, context.threadId, owner(context.user), title, at, at, context.person ? 'person' : 'ai', chat?.id ?? null, chat?.title ?? null, context.t3?.toolUseId ?? null, json(card));
    changed(owner(context.user));
    return { id, ...proposalLink(id, chat?.id ?? null) };
  }
  /**
   * A batch of photos read on the server (server/drive-photos.mjs) as a card of its own: made with the
   * batch (in the chat that asked, or the person's own), changed as it is read, put in order and applied.
   */
  const PHOTOS_STATUS = { reading: 'pending', ready: 'pending', failed: 'pending', applied: 'applied', discarded: 'discarded' };
  const photosCard = batch => ({ type: 'photos', batch: batch.id, folder: batch.folder, state: batch.status, error: batch.error ?? null, plan: batch.plan ?? null, ...JSON.parse(batch.summary_json || '{}') });
  function showPhotos(batch, context) {
    if (!context) return {};
    const at = now();
    const chat = context.t3 ? chatOfCall(context) : null;
    const id = batch.id;
    db.prepare(
      `INSERT INTO ai_proposals (id,thread_id,owner_id,changes_json,reason,status,created_at,updated_at,last_by,
       t3_thread,t3_title,t3_tool_use,sync_json) VALUES (?,?,?,'[]',?,'pending',?,?,?,?,?,?,?)`,
    ).run(id, context.threadId, owner(context.user), `Drive: ${batch.folder}`, at, at, context.person ? 'person' : 'ai', chat?.id ?? null, chat?.title ?? null, context.t3?.toolUseId ?? null, json(photosCard(batch)));
    changed(owner(context.user));
    return proposalLink(id, chat?.id ?? null);
  }
  /** A card of butterflies' photos (show_photos): shown, to read only (it is closed like a table of rows). */
  function showGallery(card, context) {
    const at = now();
    const chat = context?.t3 ? chatOfCall(context) : null;
    const id = randomUUID();
    db.prepare(
      `INSERT INTO ai_proposals (id,thread_id,owner_id,changes_json,reason,status,created_at,updated_at,last_by,
       t3_thread,t3_title,t3_tool_use,sync_json) VALUES (?,?,?,'[]',?,'pending',?,?,'ai',?,?,?,?)`,
    ).run(id, context.threadId, owner(context.user), card.title || (card.type === 'curation' ? 'Photo curation' : ''), at, at, chat?.id ?? null, chat?.title ?? null, context.t3?.toolUseId ?? null, json(card));
    changed(owner(context.user));
    return { card: id, ...proposalLink(id, chat?.id ?? null) };
  }
  function photosProgress(batch) {
    const r = anyProposal(batch.id);
    if (!r) return;
    const status = PHOTOS_STATUS[batch.status] ?? 'pending';
    const at = now();
    db.prepare(
      `UPDATE ai_proposals SET sync_json = ?, status = ?, revision = revision + 1, updated_at = ?${status === 'applied' ? ', applied_at = ?' : ''} WHERE id = ?`,
    ).run(json(photosCard(batch)), status, at, ...(status === 'applied' ? [at] : []), batch.id);
    changed(r.owner_id);
  }

  /** The writing of a card as it goes (the panel's progress bar), and how it ended. */
  function syncProgress(id, progress, planCard) {
    const r = anyProposal(id);
    if (!isSync(r)) return;
    const status = progress.state === 'writing' ? 'applying' : progress.state === 'done' ? 'applied' : 'pending';
    // Stopped half way (Google not answering, a row changed): what is left needs the folders read again.
    const card = { ...(parse(r.sync_json) ?? {}), ...(planCard ?? {}), progress, ...(status === 'pending' ? { stale: true } : {}) };
    const at = now();
    db.prepare(
      `UPDATE ai_proposals SET sync_json = ?, status = ?, revision = revision + 1, updated_at = ?${status === 'applied' ? ', applied_at = ?' : ''} WHERE id = ?`,
    ).run(json(card), status, at, ...(status === 'applied' ? [at] : []), id);
    changed(r.owner_id);
    if (card.type === 'files' && ['done', 'failed'].includes(progress.state)) curation.reconcileDrive(id, progress, planCard);
  }
  function syncView(r) {
    const card = parse(r.sync_json) ?? {};
    return {
      id: r.id,
      // A reading of the folders for Photo_links, or changes to make to the files on Drive (organize_photos).
      kind: card.type === 'files' ? 'photo_files' : card.type === 'photos' ? 'photo_review' : card.type === 'gallery' ? 'photo_gallery' : card.type === 'curation' ? 'photo_curation' : 'photo_links',
      reason: r.reason ?? '',
      status: r.status,
      sheets: ['Photo_links'],
      fields: [],
      types: {},
      revision: r.revision ?? 1,
      updatedAt: r.updated_at ?? null,
      lastBy: r.last_by ?? null,
      appliedAt: r.applied_at ?? null,
      applied: null,
      changes: [],
      sync: card,
    };
  }
  const SYNC_NOT_A_PROPOSAL = 'That is a reading of the photo folders (sync_photo_links): read them again with sync_photo_links to change it.';

  /** show_rows: a read-only table of rows beside the chat, new or (tableId) changed in place. */
  function showRows(args, context) {
    const old = args.tableId ? ownProposal(args.tableId, context.user) : null;
    if (args.tableId && !isTable(old)) return { error: 'Table not found (tableId comes from an earlier show_rows)' };
    const before = old ? (parse(old.table_json) ?? {}) : {};
    const sheet = String(args.sheet ?? before.sheet ?? '');
    const mod = moduleMap.get(sheet);
    if (!mod) return { error: `Unknown sheet ${clip(sheet, 60)}` };
    const title = clip(String(args.title ?? old?.reason ?? '').trim(), 300);
    if (!title) return { error: 'Give the table a title' };
    const rowsAsked = ['recordIds', 'filters', 'field', 'values'].some(k => args[k] !== undefined);
    if (old && sheet !== before.sheet && !rowsAsked) return { error: 'Another sheet: give its rows too' };
    const picked = rowsAsked || !old ? tableRows(sheet, args) : { ids: before.rows ?? [], missing: [] };
    if (picked.error) return picked;
    const { ids } = picked;
    // The notebook photos the rows were read from (T3 attachments, any chat's), as a page's proposal keeps
    // them, so the table can be read beside them; a table changed without photos keeps the ones it had.
    // An empty list takes them out.
    const photoGiven = args.photo !== undefined && args.photo !== null && args.photo !== '';
    const kept = parse(old?.page_json ?? 'null')?.photos ?? [];
    const given = photoGiven ? photosOf(config.t3?.home, args, kept) : { photos: [], refused: [] };
    if (given.refused.length && !given.photos.length) return { error: 'No photo by that name', photoNote: PHOTO_NOTE };
    const photos = photoGiven ? given.photos : kept;
    const { notes, skipped, offPhoto: unnamed } =
      args.notes !== undefined || !old
        ? tableNotes(args.notes, ids, mod, photos)
        : { notes: before.notes ?? {}, skipped: [], offPhoto: [] };
    // Rows placed on a photo the table does not have (counted from 1, a photo left out).
    const offPhoto = [
      ...new Set([...unnamed, ...Object.entries(notes).filter(([, n]) => n.photo >= photos.length).map(([id]) => id)]),
    ];
    // A note on a cell of a column the table lacks brings that column in.
    const noted = [...new Set(Object.values(notes).flatMap(n => [...Object.keys(n.cells ?? {}), ...(n.marked ?? [])]))];
    const keep = old && args.columns === undefined && sheet === before.sheet;
    const shown = keep
      ? { columns: [...new Set([...(before.columns ?? []), ...noted])] }
      : tableColumns(mod, ids, args, noted);
    if (shown.error) return shown;
    const labels = Object.fromEntries(ids.map(id => [id, store.getRecord(id)?.label ?? before.labels?.[id] ?? '']));
    const table = { sheet, columns: shown.columns, rows: ids, labels, notes };
    const page = photos.length ? json({ photos }) : null;
    let id, chat;
    if (old) {
      db.prepare(
        `UPDATE ai_proposals SET table_json = ?, page_json = ?, reason = ?, status = 'shown', revision = revision + 1,
         updated_at = ?, last_by = 'ai' WHERE id = ?`,
      ).run(json(table), page, title, now(), old.id);
      id = old.id;
      chat = chatOf(old, context);
    } else {
      id = randomUUID();
      const found = context.t3 ? chatOfCall(context) : null;
      chat = found?.id ?? null;
      const at = now();
      db.prepare(
        `INSERT INTO ai_proposals (id,thread_id,owner_id,changes_json,reason,status,created_at,updated_at,last_by,
         t3_thread,t3_title,t3_tool_use,table_json,page_json) VALUES (?,?,?,'[]',?,'shown',?,?,'ai',?,?,?,?,?)`,
      ).run(id, context.threadId, owner(context.user), title, at, at, chat, found?.title ?? null, context.t3?.toolUseId ?? null, json(table), page);
    }
    changed(owner(context.user));
    return {
      tableId: id,
      ...proposalLink(id, chat),
      status: 'shown to the person beside the chat',
      sheet,
      rows: ids.length,
      columns: shown.columns,
      ...(photos.length ? { photos: photos.length } : {}),
      ...(given.refused.length ? { photoNotShown: given.refused, photoNote: PHOTO_NOTE } : {}),
      ...(offPhoto.length
        ? {
            rowsOffPhotos: offPhoto.slice(0, 20),
            rowsNote: `The table has ${photos.length} photo(s), counted from 0: these rows' photo is not one of them.`,
          }
        : {}),
      ...(picked.missing.length ? { notFound: picked.missing.slice(0, 50) } : {}),
      ...(skipped.length
        ? { notesNotShown: skipped.slice(0, 20), notesNote: 'These rows or columns are not in the table: their notes were left out.' }
        : {}),
    };
  }

  /**
   * A table as the panel shows it: each row with the current values of its
   * columns (formula cells computed), its note and the notes on its cells; a
   * row gone from the sheet stays, empty and marked. `sheetStamp` changes when
   * any of its rows changes, so the panel redraws it.
   */
  function tableView(r) {
    const spec = parse(r.table_json) ?? {};
    const mod = moduleMap.get(spec.sheet);
    const columns = spec.columns ?? [];
    const versions = [];
    const { photos, ...about } = photoPage(parse(r.page_json ?? 'null')?.photos);
    const rows = (spec.rows ?? []).map(id => {
      const record = store.getRecord(id);
      const live = !!record && !record.missing;
      versions.push(live ? [record.version, record.row] : null);
      const n = spec.notes?.[id] ?? {};
      return {
        key: id,
        recordId: id,
        row: live ? record.row : null,
        label: (live && record.label) || spec.labels?.[id] || '',
        values: live ? Object.fromEntries(columns.map(f => [f, record.values?.[f] ?? null])) : {},
        ...(live ? {} : { missing: true }),
        ...(n.note ? { note: n.note } : {}),
        ...(n.cells ? { cells: n.cells } : {}),
        ...(n.highlight ? { highlight: true } : {}),
        ...(n.marked?.length ? { marked: n.marked } : {}),
        // Its place on the notebook photos, as a page's proposal row says it.
        ...(photos && (n.photo !== undefined || n.line)
          ? { page: { photo: n.photo ?? 0, ...(n.line ? { line: n.line } : {}) } }
          : {}),
      };
    });
    rows.sort((a, b) => (a.row ?? Infinity) - (b.row ?? Infinity));
    return {
      id: r.id,
      kind: 'table',
      reason: r.reason ?? '',
      status: r.status,
      sheets: [spec.sheet],
      fields: columns,
      types: Object.fromEntries(columns.map(f => [f, mod?.fields.find(x => x.key === f)?.type ?? 'text'])),
      revision: r.revision ?? 1,
      updatedAt: r.updated_at ?? null,
      lastBy: r.last_by ?? null,
      appliedAt: null,
      applied: null,
      sheetStamp: createHash('sha1').update(json(versions)).digest('base64url').slice(0, 12),
      // The notebook photos it was read from: reviewed beside them as a page's proposal is.
      ...(photos ? { page: { kind: '', sheet: spec.sheet, columns: [], keys: [], photos, ...about } } : {}),
      changes: [],
      rows,
    };
  }

  /**
   * Takes a proposal out of review (the table's «Descartar», update_proposal discard): a table shown
   * (show_rows) is closed; a proposal, discarded; one with a sheet's rows written already (applied
   * one sheet at a time), applied as it is: the rest is left out. `by`: 'person' or 'ai'. Returns
   * its new status, or null when it was no longer open.
   */
  function discardProposal(proposal, by) {
    const some = !isTable(proposal) && appliedIndexes(parse(proposal.changes_json) ?? []).length > 0;
    const curation = parse(proposal.sync_json)?.type === 'curation';
    const [from, to] = isTable(proposal) ? ['shown', 'closed'] : curation && proposal.status === 'partial' ? ['partial', 'closed'] : ['pending', some ? 'applied' : 'discarded'];
    const at = now();
    const done = db
      .prepare(`UPDATE ai_proposals SET status = ?, updated_at = ?, last_by = ?${some ? ', applied_at = ?' : ''} WHERE id = ? AND status = ?`)
      .run(to, at, by, ...(some ? [at] : []), proposal.id, from);
    if (!done.changes) return null;
    changed(proposal.owner_id);
    return to;
  }

  // ------------------------------------------------------------ a Wikiloc walk as a proposal
  /**
   * A walk's proposal nobody worked on yet: still the revision the app saved (no edit by the person
   * or the chat since), no cell typed, no doubt checked, nothing applied.
   */
  const untouched = (p, walk) =>
    p?.status === 'pending' &&
    p.last_by !== 'person' &&
    (walk.proposal_revision == null || (p.revision ?? 1) === walk.proposal_revision) &&
    !(parse(p.changes_json) ?? []).some(c => c.applied || Object.keys(c.personEdits ?? {}).length || Object.values(c.doubts ?? {}).some(d => d?.checked));

  /**
   * Monitoreo → Importar: a walk's captures as one proposal, in the review table the assistant's
   * proposals use, each row with its Wikiloc photos and notes on its cells (server/walks.mjs
   * walkRows), and the day's SamplingDay_data row. Made again (with the first CAM and tube, say)
   * while nobody has worked on the table; after that, the table or the chat changes it.
   */
  async function walkProposal(body, user) {
    if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot propose edits.');
    const walk = db.prepare('SELECT * FROM wikiloc_walks WHERE id = ?').get(clip(body.walkId, 80));
    if (!walk) return bad(404, 'not_found', 'Walk not found.');
    const before = walk.proposal_id ? anyProposal(walk.proposal_id) : null;
    if (before?.status === 'pending' && !untouched(before, walk)) {
      const m = msg('La tabla de este recorrido ya tiene cambios (tuyos o del chat): corrige ahí los CAM y tubos, o pide a Claude que los rellene');
      return { status: 409, body: { error: { code: 'walk_proposal_edited', message: m.text, messageMsg: m.msg, details: { proposalId: before.id } } } };
    }
    let built;
    try {
      built = await walkRows(store, {
        walkId: walk.id,
        date: body.date || undefined,
        collector: body.collector || undefined,
        firstCam: body.firstCam || undefined,
        firstTube: body.firstTube || undefined,
        skip: Array.isArray(body.skip) ? body.skip : [],
      });
    } catch (e) {
      return bad(e.status || 400, String(e.code || 'invalid_walk').toLowerCase(), e.message);
    }
    if (built.status !== 'ready') return { status: 409, body: { error: { code: 'walk_needs', message: built.problems?.join(' · ') || 'Not ready', details: { problems: built.problems ?? [] } } } };
    const extras = [...built.rows];
    const newRows = built.rows.map(r => ({ sheet: r.sheet, values: r.values, note: r.note }));
    const changes = [];
    if (built.samplingDay?.recordId) changes.push({ recordId: built.samplingDay.recordId, values: built.samplingDay.values, note: built.samplingDay.note });
    else if (built.samplingDay) {
      newRows.push({ sheet: built.samplingDay.sheet, values: built.samplingDay.values, note: built.samplingDay.note });
      extras.push(built.samplingDay);
    }
    if (!newRows.length && !changes.length) return bad(409, 'nothing_to_propose', 'Every point of this walk is already in the sheet.');
    const threadId = namedThread(user, 'Monitoreo');
    const context = { threadId, user, records: new Map(), sources: new Map(), results: [], proposals: [], applied: [] };
    const reason = msg('Recorrido de Wikiloc «{name}» ({date}, {collector})', {
      name: walk.name.slice(0, 80),
      date: built.walk.date.split('-').reverse().join('/'),
      collector: built.walk.collector.split(' - ')[0],
    }).text;
    // The columns a walk's capture is written with first (as Importar's grid), the sheet's rows between left out.
    const view = !built.rows.length ? null : {
      columns: ['Release_Collect', 'FieldMark_ID', 'SPECIES', 'Subspecies_Form', 'Sex', 'Collection_time', 'Transect_section', 'Flight_height', 'Cloud_cover', 'Rainfall', 'CAM_ID', 'Tube_1_id', 'ID_status', 'Notes_Collection_data'],
      between: false,
    };
    const out = proposeChanges({ reason, newRows, changes, ...(view ? { view } : {}) }, context, {
      literal: true,
      known: await latestIssues(store),
      decorate: list => {
        // New rows first, in the order given; then the day's row when it existed.
        list.forEach((c, i) => {
          const extra = c.create ? extras[i] : built.samplingDay;
          if (!extra) return;
          if (extra.hints) c.hints = { ...c.hints, ...extra.hints };
          if (extra.doubts) c.doubts = { ...c.doubts, ...extra.doubts };
          if (extra.unreadable) c.unreadable = { ...c.unreadable, ...extra.unreadable };
          if (extra.inferred?.length) c.inferred = extra.inferred.filter(f => f in c.values);
          if (extra.photos?.length) c.rowPhotos = extra.photos.map(id => ({ id, url: `api/monitoring/photos/${encodeURIComponent(id)}` }));
          if (extra.point !== undefined) c.walkPoint = extra.point;
          if (extra.mark) c.walkMark = extra.mark;
        });
      },
    });
    if (out.error) return bad(409, 'invalid_walk_rows', out.error);
    if (before?.status === 'pending') discardProposal(before, 'ai');
    db.prepare('UPDATE wikiloc_walks SET proposal_id = ?, proposal_revision = 1 WHERE id = ?').run(out.proposalId, walk.id);
    insertMessage(threadId, 'assistant', `Recorrido de Wikiloc: ${walk.name}`, [], [], context.proposals);
    // The photos' species, read in the background; the rows are marked as each one is read.
    const ids = walkIds?.start(walk.id) ?? null;
    markWalkReadings(walk.id);
    return {
      status: 201,
      body: {
        proposalId: out.proposalId,
        rows: out.rows,
        problems: built.problems,
        inSheet: built.inSheet,
        identification: ids && !ids.error ? { read: ids.read, total: ids.total, unavailable: ids.unavailable ?? null } : null,
      },
    };
  }

  /**
   * A collector new to the workbook (Monitoreo → Importar, a walk of someone not in the list):
   * their name and initials in the first free row of Lists (Abbr_name as its text, which the
   * Collector list reads at once), as a proposal to apply before their walk's rows can name them.
   */
  function collectorProposal(body, user) {
    if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot propose edits.');
    const initials = String(body.initials ?? '').trim().toUpperCase();
    const name = String(body.name ?? '').trim().replace(/\s+/g, ' ');
    if (!/^[A-ZÁÉÍÓÚÑÜ]{2,6}$/.test(initials) || name.length < 3 || name.length > 80)
      return bad(400, 'invalid_collector', 'Give the initials (2 to 6 letters) and the full name.');
    const rows = db
      .prepare("SELECT id, row_num, values_json FROM records WHERE sheet = 'Lists' AND missing = 0 AND row_num > 1 ORDER BY row_num")
      .all()
      .map(r => ({ id: r.id, row: r.row_num, values: parse(r.values_json) ?? {} }));
    const filled = v => v !== null && v !== undefined && String(v).trim() !== '';
    const abbr = `${initials} - ${name}`;
    if (rows.some(r => String(r.values.Abbr_name ?? '').trim().toLowerCase() === abbr.toLowerCase()))
      return bad(409, 'collector_exists', `${abbr} is already in Lists.`);
    const last = rows.filter(r => filled(r.values.Abbr_name) || filled(r.values.Name)).at(-1)?.row ?? 1;
    const free = rows.find(r => r.row === last + 1 && !filled(r.values.Name) && !filled(r.values.Abbreviation) && !filled(r.values.Abbr_name));
    const row = free?.row ?? last + 1;
    // Abbr_name as its text: the list takes it at once (the rows above give it by a formula, =B&" - "&A).
    const values = { Name: name, Abbreviation: initials, Abbr_name: abbr };
    const threadId = namedThread(user, 'Monitoreo');
    const context = { threadId, user, records: new Map(), sources: new Map(), results: [], proposals: [], applied: [] };
    const reason = msg('Recolector nuevo en Lists: {abbr}', { abbr }).text;
    const shared = rows.filter(r => String(r.values.Abbreviation ?? '').trim().toUpperCase() === initials);
    const out = proposeChanges(
      free ? { reason, changes: [{ recordId: free.id, values, note: reason }] } : { reason, newRows: [{ sheet: 'Lists', values, note: reason }] },
      context,
      {
        literal: true,
        decorate: list => {
          if (!shared.length) return;
          const m2 = msg('{initials} ya es de {names}: ¿otras iniciales?', { initials, names: shared.map(r => String(r.values.Name ?? '').trim()) });
          for (const c of list) c.doubts = { ...c.doubts, Abbreviation: { reason: m2.text, reasonMsg: m2.msg } };
        },
      },
    );
    if (out.error) return bad(409, 'invalid_collector', out.error);
    insertMessage(threadId, 'assistant', reason, [], [], context.proposals);
    return { status: 201, body: { proposalId: out.proposalId, collector: abbr } };
  }

  /**
   * A walk's rows (Monitoreo → Importar) whose fate (Release_Collect) the person changes in the
   * table: the cells that fate decides (lib/monitoring.ts fateValues) follow, except those the
   * person typed; `mark` then leaves to type what only the person knows (the CAM and tube of a
   * preserved one, the Insectary_ID of one sent to the insectary, the mark of a marked one).
   */
  async function walkFates(proposal, cells) {
    const asked = cells.filter(c => c.field === 'Release_Collect' && typeof c.value === 'string' && !c.use);
    if (!asked.length) return { cells: [], mark: () => {} };
    const changes = parse(proposal.changes_json) ?? [];
    const m = await monitoringLib();
    const extra = [];
    const decided = new Map();
    for (const cell of asked) {
      const c = changes.find(x => rowKey(x) === cell.key && x.walkPoint !== undefined && !x.applied);
      if (!c) continue;
      const serial = c.values.Collection_date;
      const date = typeof serial === 'number' ? isoDate(serial) : '';
      const fate = m.fateValues(cell.value, { date, markId: c.walkMark ?? null });
      const set = [];
      for (const [field, value] of Object.entries(fate.values)) {
        // A cell the person typed stays; one an earlier fate set follows the new one.
        if ((c.personEdits?.[field] && !c.fateFields?.includes(field)) || cells.some(x => x.key === cell.key && x.field === field)) continue;
        extra.push({ key: cell.key, field, value });
        set.push(field);
      }
      decided.set(cell.key, { fate: cell.value, toType: fate.toType, set });
    }
    const MANAGED = ['CAM_ID', 'Tube_1_id', 'Insectary_ID', 'FieldMark_ID'];
    return {
      cells: extra,
      mark(revised) {
        for (const c of revised) {
          const d = decided.get(rowKey(c));
          if (!d) continue;
          c.fateFields = [...new Set([...(c.fateFields ?? []), ...d.set])];
          const unreadable = { ...c.unreadable };
          for (const field of MANAGED) if (!d.toType.includes(field)) delete unreadable[field];
          for (const field of d.toType)
            if (!(field in c.values) && !unreadable[field]) {
              const m2 = msg('El destino {fate} lo pide: escríbelo (del sobre, el tubo o la jaula)', { fate: d.fate });
              unreadable[field] = { reason: m2.text, reasonMsg: m2.msg };
            }
          if (Object.keys(unreadable).length) c.unreadable = unreadable;
          else delete c.unreadable;
        }
      },
    };
  }

  /**
   * The identifier's reading of each row's photo, on the walk's pending proposal: beside the
   * species typed. The same species: a hint with how sure it is; another one, sure enough: the
   * cell doubtful with the identifier's as the other reading (the person decides); no species
   * typed: offered to fill the empty cell. Cells the person typed or checked are left alone.
   */
  function markWalkReadings(walkId) {
    const walk = db.prepare('SELECT proposal_id, proposal_revision FROM wikiloc_walks WHERE id = ?').get(String(walkId));
    const proposal = walk?.proposal_id ? anyProposal(walk.proposal_id) : null;
    if (proposal?.status !== 'pending' || !walkIds) return;
    const status = walkIds.status(walkId);
    if (status.error) return;
    const changes = parse(proposal.changes_json) ?? [];
    let touched = false;
    for (const c of changes) {
      if (!c.rowPhotos?.length || c.applied || c.personEdits?.SPECIES) continue;
      const mine = status.photos.filter(p => c.rowPhotos.some(r => r.id === p.photo));
      const best = bestReading(mine);
      if (!best) continue;
      const [top, p] = best.species[0];
      const pct = Math.round(p * 100);
      const runnerUp = best.species[1] ? `${best.species[1][0]} ${Math.round(best.species[1][1] * 100)} %` : '—';
      const typed = String(c.values.SPECIES ?? '').trim();
      const stamp = `${top}:${pct}`;
      if (c.walkReading === stamp) continue;
      c.walkReading = stamp;
      touched = true;
      const sure = p >= 0.6;
      if (!typed) {
        if (c.unreadable?.SPECIES) {
          const m = sure
            ? msg('El identificador de fotos dice {species} ({pct} %): haz clic para usarla, o escribe otra', { species: top, pct })
            : msg('El identificador de fotos duda: {species} ({pct} %), luego {next}', { species: top, pct, next: runnerUp });
          // What the note wrote stays offered beside the identifier's.
          const written = (c.unreadable.SPECIES.partial ?? []).filter(v => v !== top && !c.unreadable.SPECIES.identifier?.includes?.(v));
          c.unreadable.SPECIES = { ...c.unreadable.SPECIES, reason: m.text, reasonMsg: m.msg, partial: [top, ...written], identifier: [top] };
        }
        continue;
      }
      if (c.doubts?.SPECIES?.checked) continue;
      if (sure && typed === top) {
        const m = msg('El identificador de fotos coincide: {species} ({pct} %)', { species: top, pct });
        c.hints = { ...c.hints, SPECIES: { text: m.text, msg: m.msg } };
      } else if (sure) {
        const m = msg('El identificador de fotos dice {species} ({pct} %), no {typed}: mira la foto y decide', { species: top, pct, typed });
        c.doubts = { ...c.doubts, SPECIES: { ...(c.doubts?.SPECIES ?? {}), alternatives: [top], reason: m.text, reasonMsg: m.msg, identifier: true } };
      } else {
        const m = msg('El identificador de fotos duda: {species} ({pct} %), luego {next}', { species: top, pct, next: runnerUp });
        c.hints = { ...c.hints, SPECIES: { text: m.text, msg: m.msg } };
      }
    }
    if (!touched) return;
    // The app's own revision: it still counts as untouched when it was untouched before.
    const fresh = walk.proposal_revision != null && (proposal.revision ?? 1) === walk.proposal_revision;
    const saved = saveRevision(proposal, changes, 'ai');
    if (fresh && typeof saved === 'number') db.prepare('UPDATE wikiloc_walks SET proposal_revision = ? WHERE id = ?').run(saved, String(walkId));
  }

  /**
   * get_walk: the walk once read; while the home computer reads it, the answer waits for it (a
   * minute and a half at most, as drive_photos), checking every few seconds. A reading Wikiloc's
   * Cloudflare check stopped points to the walk's GPX, imported in Monitoreo → Importar.
   */
  async function getWalk(args) {
    const given = {
      walkId: args.walkId ? clip(args.walkId, 60) : undefined,
      url: args.url ? clip(args.url, 500) : undefined,
      date: args.date ? clip(args.date, 10) : undefined,
      collector: args.collector ? clip(args.collector, 120) : undefined,
    };
    const end = Date.now() + (config.walkWaitMs ?? WALK_WAIT_MS);
    let out = await walkDraft(store, given);
    while (['queued', 'running'].includes(out?.status) && out.workerOnline && Date.now() < end) {
      await new Promise(resolve => setTimeout(resolve, Math.min(config.walkPollMs ?? WALK_POLL_MS, Math.max(end - Date.now(), 0))));
      out = await walkDraft(store, given);
    }
    if (out?.status === 'failed' && /cloudflare/i.test(String(out.message ?? '')))
      return {
        ...out,
        next: "Wikiloc's Cloudflare check stopped the home computer. The person downloads the walk's GPX in Wikiloc and opens it in Monitoreo → Importar («Elegir GPX de Wikiloc»), which reads it with its GPS times.",
      };
    return out;
  }

  /**
   * A proposal applied one sheet at a time and then taken out of review: the rows written and those
   * left out, each { rows, sheets, labels } ({} when it was written whole, or not at all).
   */
  function writtenParts(changes) {
    const rows = changes.filter(c => !c.context && !c.placeholder);
    const written = rows.filter(c => c.applied);
    const left = rows.filter(c => !c.applied && Object.keys(c.values ?? {}).length);
    if (!written.length || !left.length) return {};
    const part = list => ({ rows: list.length, sheets: [...new Set(list.map(c => c.sheet))], labels: list.slice(0, 30).map(c => c.label) });
    return { written: part(written), notWritten: part(left) };
  }

  /**
   * update_proposal on a proposal that is no longer pending: what became of it (when, by whom)
   * and where its rows go from here.
   */
  function closedAnswer(proposal) {
    const about = { proposalId: proposal.id, status: proposal.status, ...closedOf(proposal) };
    if (proposal.status === 'applied') {
      const parts = writtenParts(parse(proposal.changes_json) ?? []);
      // Not an error (4 Nov eval, D14: chats asked to correct an applied draft hit this as a failed call): what became of
      // it and where the change goes now.
      return {
        next: 'propose_changes',
        note: parts.written
          ? `Applied in part: its ${parts.written.sheets.join(', ')} rows are in the sheet, its ${parts.notWritten.sheets.join(', ')} rows were left out. More changes go in a new proposal (propose_changes, or match_notebook for a page).`
          : 'Applied: its rows are in the sheet. More changes to them go in a new proposal (propose_changes, or match_notebook for a page); notes beside its photo without changes, in a table (show_rows).',
        ...about,
        ...parts,
      };
    }
    if (proposal.status === 'discarded')
      return { error: 'Discarded: nothing of it was written. To write it after all, draft it again (propose_changes).', ...about };
    return { error: notPending(proposal), ...about };
  }

  /** update_proposal: the assistant revises a pending proposal the person is looking at. */
  function updateProposal(args, context, known = null) {
    const proposal = ownProposal(args.proposalId, context.user);
    if (!proposal) {
      const other = readableProposal(args.proposalId, context.user);
      if (other)
        return {
          error: `${personName(other.owner_id)}'s ${isTable(other) ? 'table' : 'proposal'}: read-only from your chats (get_proposal). They change it, or anyone from its table; your own changes go in a new proposal.`,
        };
    }
    if (isSync(proposal) && args.discard !== true) return { error: SYNC_NOT_A_PROPOSAL };
    // Taken out of review: discarded (a table, closed); nothing is written.
    if (args.discard === true) {
      if (!proposal) return { error: 'Proposal not found' };
      const also = Object.keys(args).filter(k => !['proposalId', 'discard'].includes(k) && args[k] !== undefined && args[k] !== null);
      if (also.length) return { error: `discard takes the whole proposal out of review: give it alone (${clip(also.join(', '), 80)} given too)` };
      if (!isTable(proposal) && !EDITORS.includes(context.user.role)) return { error: 'Your role cannot propose edits' };
      const open = isTable(proposal) ? proposal.status === 'shown' : proposal.status === 'pending';
      if (!open) return closedAnswer(proposal);
      const to = discardProposal(proposal, 'ai');
      // A proposal applied one sheet at a time keeps the rows written: which, and which were left out.
      const parts = to === 'applied' ? writtenParts(parse(proposal.changes_json) ?? []) : {};
      return to ? { proposalId: proposal.id, status: to, ...parts } : closedAnswer(ownProposal(proposal.id, context.user));
    }
    // A table shown with show_rows takes its photos here too, as show_rows with tableId does.
    if (isTable(proposal)) {
      const other = Object.keys(args).filter(k => !['proposalId', 'photo', 'rotate'].includes(k) && args[k] !== undefined && args[k] !== null);
      if (args.photo === undefined || other.length)
        return { error: `That is a table shown with show_rows: it changes nothing. Change it with show_rows tableId (${clip(other.join(', ') || 'no photo', 80)} given here).` };
      return showRows({ tableId: proposal.id, photo: args.photo, rotate: args.rotate }, context);
    }
    if (!EDITORS.includes(context.user.role)) return { error: 'Your role cannot propose edits' };
    if (!proposal) return { error: 'Proposal not found' };
    if (proposal.status !== 'pending') return closedAnswer(proposal);
    const changes = parse(proposal.changes_json) ?? [];
    // A rack deposit's rows follow its rack: what the rack decides changes with rack_deposit, as the person's edits do.
    if (isDeposit(proposal)) {
      const shown = depositPage(proposal).deposit;
      const decided = new Set(RACK_ROW_FIELDS.map(f => f.toLowerCase()));
      const touches = list => (Array.isArray(list) ? list : []).some(r => Object.keys(r?.values ?? {}).some(f => decided.has(f.toLowerCase())));
      const named = r => String(r ?? '').trim().toLowerCase();
      const rowOf = r => (Number.isInteger(r) ? changes[r] : changes.find(c => c.recordId === String(r) || named(c.label) === named(r) || named(c.values?.Tube_ID) === named(r)));
      const removes = (Array.isArray(args.removeRows) ? args.removeRows : []).some(r => rowOf(r) && rowWell(shown, rowOf(r)));
      if (touches(args.rows) || touches(args.changes) || touches(args.newRows) || removes)
        return {
          error:
            "A rack deposit's tube-locations rows follow its rack: Tube_ID and Tube_location change with rack_deposit (fill, move), Rack_ID with rack_deposit rack_id, Sort is numbered on its own, and leave_out takes a tube's row out. Their other columns change here.",
        };
    }
    const problems = [];
    // A row of the proposal by its index, or by its recordId, ID or label (W2B).
    const rowIndex = (r, at) => {
      if (Number.isInteger(r?.index)) return r.index;
      const name = r?.recordId ?? r?.id;
      if (name === undefined || name === null || String(name).trim() === '') {
        problems.push(`${at}: give the row's index (or its ID)`);
        return -1;
      }
      const text = String(name).trim().toLowerCase();
      let i = changes.findIndex(c => c.recordId === String(name));
      if (i < 0) {
        const named = changes.flatMap((c, j) => (String(c.label ?? '').trim().toLowerCase() === text ? [j] : []));
        if (named.length > 1) {
          problems.push(`${at}: ${clip(name, 60)} names rows ${named.join(', ')} of the proposal; give the index`);
          return -1;
        }
        i = named[0] ?? -1;
      }
      if (i < 0) {
        const { ids } = resolveRows(store, [r.recordId !== undefined ? { recordId: r.recordId } : { id: r.id, sheet: r.sheet }]);
        if (ids[0]) i = changes.findIndex(c => c.recordId === ids[0]);
      }
      if (i < 0) problems.push(`${at}: ${clip(name, 60)} is not a row of this proposal; give its index, or add it with changes`);
      return i;
    };
    // The assistant's values: null takes back its change to a cell, { clear: true } empties it, notes are added.
    const own = (i, values, at) => {
      const row = changes[i];
      const named = row ? sheetNames(row.sheet, values, at) : { values };
      if (named.error) problems.push(named.error);
      const record = row && !row.create ? store.getRecord(row.recordId) : null;
      return fromAssistant(record, named.values ?? {}, context.user, { keepDrops: true }).values;
    };
    const rowArgs = Array.isArray(args.rows) ? args.rows : [];
    const set = rowArgs.map((r, k) => {
      const ref = rowIndex(r, `rows[${k}]`);
      return { ref, values: own(ref, r?.values, `rows[${k}]`), note: r?.note, highlight: r?.highlight };
    });
    // Doubtful cells the person confirmed in the chat ("sí, es un 7").
    const check = rowArgs.flatMap((r, k) => {
      const ref = set[k].ref;
      if (ref < 0 || !Array.isArray(r?.checked)) return [];
      return r.checked
        .filter(f => typeof f === 'string')
        .map(field => ({ ref, field: changes[ref] ? (columnOf(changes[ref].sheet, field).key ?? field) : field, checked: true, how: 'chat' }));
    });
    const listed = withRecordIds(args.changes);
    if (listed.error) return listed;
    const extra = assistantArgs({ changes: [], newRows: args.newRows }, context.user);
    if (extra.error) return extra;
    const add = { changes: [], newRows: extra.args.newRows };
    // A row already in the proposal is revised, not added twice.
    for (const [k, c] of listed.changes.entries()) {
      const i = changes.findIndex(r => !r.create && r.recordId === c.recordId);
      if (i >= 0) set.push({ ref: i, values: own(i, c.values, `changes[${k}]`), note: c.note, highlight: c.highlight });
      else {
        const more = assistantArgs({ changes: [c] }, context.user);
        if (more.error) return more;
        add.changes.push(...more.args.changes);
      }
    }
    // Rows to take out, by index or ID.
    const remove = (Array.isArray(args.removeRows) ? args.removeRows : [])
      .map((r, k) => (Number.isInteger(r) ? r : typeof r === 'string' ? rowIndex({ id: r }, `removeRows[${k}]`) : -1))
      .filter(i => i >= 0);
    if (problems.length) return { error: 'Nothing was changed', problems: problems.slice(0, 20) };
    // The page's photos (T3 attachments, this chat's or an older one's), for a proposal made without them.
    const given = args.photo ? photosOf(config.t3?.home, args, parse(proposal.page_json ?? 'null')?.photos) : null;
    if (given && !given.photos.length) return { error: 'No photo by that name', photoNote: PHOTO_NOTE };
    const viewGiven = args.view !== undefined && args.view !== null;
    if (!set.length && !check.length && !remove.length && !add.changes.length && !add.newRows.length && !args.reason && !given && !viewGiven)
      return { error: 'Give rows, changes, newRows, removeRows, photo or view' };
    const out = reviseChanges(changes, { set, check, remove, add }, { by: 'ai', force: !!args.overridePersonEdits, user: context.user });
    if (out.rejected.length) return { error: 'Nothing was changed', problems: out.rejected.slice(0, 20) };
    const oldView = parse(proposal.view_json ?? 'null');
    const viewLeftOut = [];
    const view = viewGiven ? readView(args.view, [...new Set(out.changes.map(c => c.sheet))], oldView, viewLeftOut) : oldView;
    if (view?.error) return { error: 'Nothing was changed', problems: [view.error] };
    const reason = args.reason ? clip(args.reason, 500) : null;
    const viewChanged = json(view) !== json(oldView);
    const unchanged = json(out.changes) === json(changes) && !reason && !given && !viewChanged;
    // Its photos and view go with the revision, in one write.
    const also = {
      ...(given ? { page_json: json({ ...(parse(proposal.page_json ?? 'null') ?? {}), photos: given.photos }) } : {}),
      ...(viewChanged ? { view_json: view ? json(view) : null } : {}),
    };
    const revision = unchanged ? proposal.revision : saveRevision(proposal, out.changes, 'ai', reason, null, also);
    if (revision === null) return { error: 'The proposal is no longer pending' };
    if (revision === false) return { error: `Nothing was changed. ${EDITED_MEANWHILE}` };
    const table = proposalTable(out.changes, proposal);
    const revised = args.full === true ? slimRows(table) : revisedRows(changes, out.changes, table, proposal);
    // The formulas' cost, when the revision wrote formulas.
    const formulaCost = !unchanged && out.changes.some(c => c.formulaCells?.length) ? formulaCostAnswer(proposalFormulaCost(store, out.changes)) : null;
    return {
      proposalId: proposal.id,
      ...proposalLink(proposal.id, chatOf(proposal, context)),
      revision,
      ...(unchanged ? { unchanged: true } : {}),
      ...(given ? { photos: given.photos.length, ...(given.refused.length ? { photoNotShown: given.refused } : {}) } : {}),
      ...revised,
      ...(revised.sameChange && args.full !== true ? { sameChange: revised.sameChange.map(g => ({ ...g, indexes: rangesOf(g.indexes) })) } : {}),
      // About the rows this revision changed (every row, with full).
      ...(unchanged
        ? {}
        : lookAtRows(out.changes, known, revised.changed && new Set([...revised.changed, ...(revised.sameChange ?? [])].flatMap(v => v.indexes ?? [v.index])))),
      ...formulaAnswer(
        unchanged ? [] : out.changes,
        out.leftOut,
        revised.changed ? new Set(revised.changed.flatMap(v => v.indexes ?? [v.index])) : null,
      ),
      ...(formulaCost ? { formulaCost } : {}),
      ...(viewLeftOut.length ? { viewLeftOut, viewLeftOutNote: VIEW_LEFT_OUT_NOTE } : {}),
      ...(out.conflicts.length
        ? {
            conflicts: out.conflicts,
            note: 'The person edited these cells by hand; they were kept. Tell the person, and only replace them (overridePersonEdits) if they ask.',
          }
        : {}),
    };
  }

  /**
   * A notebook page matched again (match_notebook with replaceProposalId) takes
   * the place of the page's proposal, keeping its id. The person's cells stay,
   * and are conflicts where the new match reads something else. The assistant's
   * own edits (update_proposal: cells, notes, highlight, rows it added) stay too,
   * unless the new reading of that cell (or line) differs from the one it
   * edited: then the reading wins and the edit is listed in `replacedAiEdits`.
   */
  function carryPersonEdits(old, fresh, user) {
    const sameRow = (a, b) =>
      a.create ? b.create && a.sheet === b.sheet && !!a.label && a.label === b.label : !b.create && a.recordId === b.recordId;
    // New rows keep their key, so the table keeps its ticks.
    const keyed = fresh.map(c => {
      const before = c.create && old.find(o => sameRow(o, c));
      return before ? { ...c, clientId: before.clientId } : c;
    });
    // Doubtful cells already checked stay checked while the new reading gives the same value.
    let rows = carryChecks(old, keyed, sameRow, same);
    const conflicts = [];
    const replacedAiEdits = [];
    // The assistant's edits first (the person's go over them).
    const aiSet = [];
    for (const o of old) {
      const i = rows.findIndex(c => sameRow(o, c));
      if (i < 0) {
        // A row it added that the page does not give (a wild-caught butterfly's Collection_data row).
        if (o.aiAdded) rows.push(o);
        continue;
      }
      if (o.highlight) rows[i] = { ...rows[i], highlight: true };
      if (o.aiNote) {
        if ((rows[i].note ?? '') === o.aiNote.read) rows[i] = { ...rows[i], note: o.note, aiNote: o.aiNote };
        else replacedAiEdits.push({ label: rows[i].label, field: 'note', yours: o.note, reading: rows[i].note ?? '' });
      }
      for (const [field, mark] of Object.entries(o.aiEdits ?? {})) {
        if (o.personEdits?.[field]) continue;
        const yours = proposedOf(o, field);
        const reading = proposedOf(rows[i], field);
        const unchanged = reading === undefined || mark.read === undefined ? reading === mark.read : same(reading, mark.read);
        if (unchanged) aiSet.push({ ref: i, values: { [field]: yours === undefined ? DROP : yours } });
        else if (yours === undefined ? reading !== undefined : reading === undefined || !same(reading, yours))
          replacedAiEdits.push({ label: rows[i].label, field, yours: yours ?? 'no change', reading: reading ?? 'no change' });
      }
    }
    if (aiSet.length) {
      const kept = reviseChanges(rows, { set: aiSet }, { by: 'ai', force: true, user });
      rows = kept.changes;
      for (const r of kept.rejected) replacedAiEdits.push({ label: r.label, field: r.field, message: `Your value no longer fits: ${r.message}` });
    }
    const set = [];
    for (const o of old) {
      const edits = Object.entries(o.personEdits ?? {});
      if (!edits.length) continue;
      const i = rows.findIndex(c => sameRow(o, c));
      if (i < 0) {
        conflicts.push({ label: o.label, sheet: o.sheet, field: null, message: 'A row the person edited is no longer in the match; their edits were dropped' });
        continue;
      }
      for (const [field, mark] of edits) {
        const person =
          field in o.values ? o.values[field] : o.create ? null : (store.getRecord(o.recordId)?.values?.[field] ?? null);
        const ai = proposedOf(rows[i], field);
        if (ai !== undefined && !same(ai, person) && !same(ai, mark.ai))
          conflicts.push({ index: i, label: rows[i].label, field, person, yours: ai });
        set.push({ ref: i, values: { [field]: person } });
      }
    }
    const out = reviseChanges(rows, { set }, { by: 'person', user });
    for (const r of out.rejected) conflicts.push({ ...r, message: `The person's value no longer fits: ${r.message}` });
    return { changes: out.changes, conflicts, replacedAiEdits };
  }

  /**
   * Whether a failed apply wrote nothing: the save refused it as a whole (a conflict, a check, Google
   * refusing a protected cell: Google writes all or nothing), not a write left unconfirmed or an
   * unexpected error.
   */
  const nothingWritten = e => REFUSED_WHOLE.has(e?.code);
  /** A failed apply as kept with the proposal (last_error_json): its code, words, when, and the cells refused. */
  function lastErrorOf(e) {
    const items = (e?.details?.items ?? []).slice(0, 5).map(i => ({
      ...(i.field ? { field: i.field } : {}),
      ...(i.code ? { code: i.code } : {}),
      message: clip(i.message, 200),
      ...(i.messageMsg ? { messageMsg: i.messageMsg } : {}),
    }));
    return {
      code: e?.code ?? 'SERVER_ERROR',
      message: clip(e?.message, 300),
      ...(e?.messageMsg ? { messageMsg: e.messageMsg } : {}),
      at: now(),
      ...(items.length ? { items } : {}),
      ...(e?.details?.protected?.length ? { protected: e.details.protected.slice(0, 10) } : {}),
    };
  }

  /** A row an apply writes: with values, not a line shown for context, not written by an earlier apply of its sheet. */
  const toApply = c => !!c && !c.context && !c.applied && Object.keys(c.values ?? {}).length > 0;
  /** The sheets with rows still to apply (once one sheet's rows were applied). */
  const sheetsLeft = changes => [...new Set(changes.filter(toApply).map(c => c.sheet))];
  /** The rows earlier applies wrote (their indexes): marked with ✓ in the table. */
  const appliedIndexes = changes => changes.flatMap((c, i) => (c.applied ? [i] : []));

  /**
   * Why a proposal is not pending, in its status's words: applied, or needs_review with what its
   * last write said (or that Google did not confirm it), for apply_proposal and update_proposal.
   */
  function notPending(proposal) {
    const status = proposal.status;
    const last = parse(proposal.last_error_json ?? 'null');
    if (status === 'applied') return 'Proposal has already been applied.';
    if (status === 'needs_review')
      return last
        ? `Proposal is needs_review: its last write failed: ${last.message}. Its rows may be partly written: compare them with the sheet (get_proposal: sheetCheck) before drafting what is missing.`
        : 'Proposal is needs_review: it was sent to Google Sheets and not confirmed in full. The app compares its rows with the sheet after each sync (get_proposal: sheetCheck); draft only what is missing.';
    if (status === 'queued') return 'Proposal is already waiting for Google: it is written when Google answers.';
    if (status === 'applying') return 'Proposal is being applied now.';
    return `Proposal is ${status}.`;
  }

  /**
   * Writes the chosen rows of a proposal as one save (undoable in Historial).
   * Cells edited in the sheet since they were read keep the sheet's value unless
   * the person chose the proposal's (server/sheet-edits.mjs): listed in the
   * answer as `keptFromSheet`. One edited again after the person chose stops it.
   * `sheets`: only the rows of those sheets (a notebook page's Insectary_data rows
   * before its Collection_data rows): once written, the proposal stays pending with
   * the other sheets' rows, applied with the last of them.
   */
  async function applyProposal(proposal, user, { requestId, indexes, reason, doubtful = null, sheets = null }) {
    if (isTable(proposal)) throw Object.assign(new Error(NOT_A_PROPOSAL), { status: 409, code: 'read_only_table' });
    if (isSync(proposal)) throw Object.assign(new Error(SYNC_NOT_A_PROPOSAL), { status: 409, code: 'photo_links' });
    if (proposal.status === 'queued')
      throw Object.assign(new Error('Proposal is already waiting for Google: it is written when Google answers.'), {
        status: 409,
        code: 'proposal_used',
      });
    if (proposal.status !== 'pending') throw Object.assign(new Error(notPending(proposal)), { status: 409, code: 'proposal_used' });
    if (!EDITORS.includes(user.role))
      throw Object.assign(new Error('Your role cannot apply changes.'), { status: 403, code: 'forbidden' });
    // A rack with a tube moved in its row onto another tube's well: resolved on its grid first.
    if (isDeposit(proposal) && (depositPage(proposal).deposit.racks ?? []).some(r => r.conflicts?.length))
      throw Object.assign(new Error(RACK_CONFLICT), { status: 409, code: 'rack_conflict' });
    // A row whose record a sync replaced (same sheet row and label, a new record): applied to that one.
    const all = (parse(proposal.changes_json) ?? []).map(c => {
      if (c.create || c.context || !c.recordId) return c;
      const record = currentRecord(store, c);
      return record && record.id !== c.recordId ? { ...c, recordId: record.id } : c;
    });
    // A row left without values (the person emptied it in the table) has nothing to write, a
    // notebook line shown only for context (match_notebook includeUnchanged) is never written, and a
    // row an earlier apply of one sheet wrote is not written again.
    const only = Array.isArray(sheets) && sheets.length ? new Set(sheets.map(String)) : null;
    if (only && ![...only].every(s => all.some(c => c.sheet === s)))
      throw Object.assign(new Error(`The proposal has no rows of ${[...only].filter(s => !all.some(c => c.sheet === s)).join(', ')}.`), {
        status: 400,
        code: 'unknown_sheet',
      });
    const picked = (
      Array.isArray(indexes) && indexes.length ? [...new Set(indexes.map(Number))].filter(i => all[i]) : all.map((_, i) => i)
    ).filter(i => toApply(all[i]) && (!only || only.has(all[i].sheet)));
    // The sheet's edits since the proposal was read: kept (left out), or written over as the person chose.
    const sheet = resolveSheetEdits(store, picked.map(i => [i, all[i]]));
    if (sheet.again.length)
      throw Object.assign(new Error(`${sheet.again.length} cells were edited in the sheet again after you chose; look at them first.`), {
        status: 409,
        code: 'sheet_changed_again',
        details: { again: sheet.again },
      });
    const resolved = new Map(sheet.writes);
    // As written: the rows with the sheet's edits resolved (the rest of the proposal as it is).
    const effective = all.map((c, i) => resolved.get(i) ?? c);
    const chosen = picked.filter(i => resolved.has(i) && Object.keys(resolved.get(i).values ?? {}).length);
    // Unreadable cells still empty: never written (they stay as the sheet has them), listed in the answer.
    const unreadable = unfilledUnreadable(all);
    const keptFromSheet = sheet.kept.length ? { keptFromSheet: sheet.kept } : {};
    if (!chosen.length)
      throw Object.assign(
        new Error(
          sheet.kept.length
            ? 'Nothing to write: the sheet was edited in every cell chosen, and its values are kept.'
            : unreadable.length
              ? 'Nothing to write yet: only unreadable cells, still empty.'
              : 'No rows selected.',
        ),
        { status: 400, code: 'nothing_selected', details: { ...(unreadable.length ? { unreadable } : {}), ...keptFromSheet } },
      );
    // Doubtful cells nobody looked at: the person decides first (apply them anyway, or only the sure cells).
    const unchecked = uncheckedDoubts(effective, chosen);
    if (unchecked.length && doubtful !== 'confirm' && doubtful !== 'skip')
      throw Object.assign(new Error(`${unchecked.length} doubtful cells have not been checked.`), {
        status: 409,
        code: 'doubtful_unchecked',
        details: { doubtful: unchecked, unreadable },
      });
    const who = clip(user.displayName || user.username || owner(user), 80);
    // Applied anyway: those cells count as confirmed by the person (kept with the proposal).
    const confirm = rows =>
      doubtful === 'confirm'
        ? rows.map((c, i) =>
            chosen.includes(i) ? unchecked.filter(u => u.index === i).reduce((row, u) => setChecked(row, u.field, true, who, 'apply'), c) : c,
          )
        : rows;
    const kept = confirm(all);
    const ready = confirm(effective);
    const writes = chosen
      .map(i => [i, doubtful === 'skip' ? withoutUnchecked(ready[i]) : ready[i]])
      .filter(([, c]) => Object.keys(c.values ?? {}).length);
    const written = writes.map(([i]) => i);
    if (!writes.length) throw Object.assign(new Error('Only doubtful cells were left to write.'), { status: 400, code: 'nothing_selected' });
    // Only the revision checked here is written: one the assistant (in its worker) revised meanwhile is looked at again.
    const claimed = db
      .prepare("UPDATE ai_proposals SET status = 'applying' WHERE id = ? AND status = 'pending' AND revision = ?")
      .run(proposal.id, proposal.revision ?? 1);
    if (!claimed.changes) {
      if (db.prepare('SELECT status FROM ai_proposals WHERE id = ?').get(proposal.id)?.status === 'pending')
        throw Object.assign(new Error('La propuesta cambió mientras la revisabas: mira la tabla y vuelve a aplicar.'), {
          status: 409,
          code: 'proposal_changed',
        });
      throw Object.assign(new Error('Proposal is already being applied.'), { status: 409, code: 'proposal_used' });
    }
    changed(proposal.owner_id);
    // This apply in the proposal's list of them; its rows carry its number once written (`applied`).
    const applies = parse(proposal.applies_json ?? 'null') ?? [];
    const n = (applies.at(-1)?.n ?? 0) + 1;
    const inThis = new Set(picked);
    const marked = kept.map((c, i) => (inThis.has(i) ? { ...c, applied: n } : c));
    // Rows of other sheets still to apply: the proposal stays pending for them.
    const left = only ? sheetsLeft(marked) : [];
    const before = all.flatMap((c, i) => (c.applied ? [i] : []));
    const appliedRows = [...new Set([...before, ...written])].sort((a, b) => a - b);
    const entry = status => ({
      n,
      at: now(),
      by: who,
      sheets: only ? [...only] : null,
      rows: written.length,
      status,
      ...(left.length ? { left } : {}),
    });
    // A formula cell's text is written as a formula; any other "=..." stays text.
    const rows = writes.map(([, c]) =>
      c.formulaCells?.length
        ? { ...c, values: Object.fromEntries(Object.entries(c.values).map(([f, v]) => [f, c.formulaCells.includes(f) ? { formula: v } : v])) }
        : c,
    );
    // One save takes MAX_BATCH rows: a longer proposal (formulas only) is written in parts, in order,
    // each a save of its own (undone on its own in Historial).
    const parts = [];
    for (let i = 0; i < rows.length; i += MAX_BATCH) parts.push(rows.slice(i, i + MAX_BATCH));
    const results = [];
    try {
      // While Google does not answer (the workbook recalculating, a restart) the save waits in the
      // app (server/outbox.mjs): the proposal is `queued`, and applied once the save is written.
      for (const [n, part] of parts.entries())
        results.push(
          await store.applyProposal(part, {
            user,
            requestId: parts.length > 1 ? `${requestId}:${n + 1}` : requestId,
            reason: clip(reason || proposal.reason, 500),
            outbox: { kind: 'proposal', ref: proposal.id },
          }),
        );
      const queued = results.findLast(r => r?.status === 'queued');
      const result =
        results.length === 1
          ? results[0]
          : {
              status: queued ? 'queued' : results.every(r => ['verified', 'unchanged'].includes(r?.status)) ? 'verified' : 'uncertain',
              actions: results.flatMap(r => r?.actions ?? []),
              records: results.flatMap(r => r?.records ?? []),
              created: results.flatMap(r => r?.created ?? []),
              ...(queued ? { outboxId: queued.outboxId, workbook: queued.workbook } : {}),
              parts: results.length,
            };
      const outcome =
        result?.status === 'queued' ? 'queued' : ['verified', 'unchanged'].includes(result?.status) ? 'applied' : 'needs_review';
      // One sheet's rows written, others still to apply: pending again (each apply in applies_json).
      const status = outcome === 'applied' && left.length ? 'pending' : outcome;
      const created = {
        ...(parse(proposal.created_json ?? 'null') ?? {}),
        ...Object.fromEntries((result?.created ?? []).map(c => [c.clientId, c.recordId])),
      };
      db.prepare(
        'UPDATE ai_proposals SET status = ?, applied_at = ?, applied_json = ?, created_json = ?, changes_json = ?, applies_json = ?, updated_at = ?, last_error_json = NULL WHERE id = ?',
      ).run(
        status,
        status === 'applied' ? now() : null,
        json(appliedRows),
        json(created),
        json(marked),
        json([...applies, entry(outcome)]),
        now(),
        proposal.id,
      );
      // Agreed issues of the Revisión tab whose rows were written: now applied.
      const issueIds = parse(proposal.issues_json ?? 'null');
      if (status === 'applied' && issueIds?.length)
        markApplied(store, issueIds, { recordIds: new Set(appliedRows.map(i => all[i].recordId)), proposalId: proposal.id, user });
      return {
        proposalId: proposal.id,
        status,
        applied: written,
        ...(left.length ? { left } : {}),
        result,
        ...(status === 'queued' ? { outboxId: result.outboxId, workbook: result.workbook } : {}),
        ...(unchecked.length ? { doubtful: { count: unchecked.length, how: doubtful } } : {}),
        ...(unreadable.length ? { unreadable } : {}),
        ...keptFromSheet,
      };
    } catch (cause) {
      // The save refused it as a whole (nothing was written): still pending, to look at and apply again.
      // A cell someone changed in the sheet the app had not read yet is read now, so the table shows it.
      // A later part refused after earlier parts were written: to review (the written parts stay).
      // Refused before anything was written (a conflict, Google refusing a protected cell): still pending, with why.
      const refused = !results.length && nothingWritten(cause);
      db.prepare('UPDATE ai_proposals SET status = ?, last_error_json = ? WHERE id = ?').run(
        refused ? 'pending' : 'needs_review',
        json(lastErrorOf(cause)),
        proposal.id,
      );
      // Maybe written in part: its rows marked as this apply's, to compare with the sheet (checkNeedsReview).
      if (!refused)
        db.prepare('UPDATE ai_proposals SET changes_json = ?, applies_json = ?, applied_json = ?, updated_at = ? WHERE id = ?').run(
          json(marked),
          json([...applies, entry('needs_review')]),
          json(appliedRows),
          now(),
          proposal.id,
        );
      if (results.length) cause.details = { ...(cause.details ?? {}), writtenParts: results.length, parts: parts.length };
      if (refused) await readAgain(cause.details?.items ?? []);
      throw cause;
    } finally {
      changed(proposal.owner_id);
    }
  }

  /**
   * A queued proposal's save settled (server/outbox.mjs): written (applied), refused as a whole
   * (pending again, its cells read again), or Google refused it (needs_review).
   */
  function queuedSettled(item) {
    const proposal = db.prepare("SELECT * FROM ai_proposals WHERE id = ? AND status = 'queued'").get(item.ref);
    if (!proposal) return;
    // A proposal written in parts (requestId:1, :2…): settled once its last part waiting here is.
    const base = String(item.request_id ?? '').replace(/:\d+$/, '');
    const siblings = /:\d+$/.test(String(item.request_id ?? ''))
      ? db.prepare("SELECT * FROM outbox WHERE kind = 'proposal' AND ref = ? AND request_id LIKE ? ORDER BY rowid").all(item.ref, `${base}:%`)
      : [item];
    if (siblings.some(s => !['done', 'conflict', 'failed'].includes(s.status))) return;
    // The apply waiting (the last of applies_json): how many rows it wrote, and whether it was one sheet's.
    const applies = parse(proposal.applies_json ?? 'null') ?? [];
    const last = applies.at(-1)?.status === 'queued' ? applies.at(-1) : null;
    const settle = status => (last ? json([...applies.slice(0, -1), { ...last, status }]) : proposal.applies_json ?? null);
    const parts = Math.ceil((last?.rows ?? parse(proposal.applied_json)?.length ?? 1) / MAX_BATCH);
    const someWritten = siblings.length < parts || siblings.some(s => s.status === 'done');
    const unsettled = siblings.find(s => s.status !== 'done');
    if (unsettled && someWritten) {
      db.prepare("UPDATE ai_proposals SET status = 'needs_review', applies_json = ? WHERE id = ?").run(settle('needs_review'), proposal.id);
      changed(proposal.owner_id);
      return;
    }
    item = unsettled ?? item;
    const changes = parse(proposal.changes_json) ?? [];
    if (item.status === 'done') {
      const created = {
        ...(parse(proposal.created_json ?? 'null') ?? {}),
        ...Object.fromEntries(siblings.flatMap(s => parse(s.result_json)?.created ?? []).map(c => [c.clientId, c.recordId])),
      };
      // One sheet's rows written, others still to apply: pending again.
      const status = last?.sheets && sheetsLeft(changes).length ? 'pending' : 'applied';
      db.prepare('UPDATE ai_proposals SET status = ?, applied_at = ?, created_json = ?, applies_json = ?, updated_at = ? WHERE id = ?').run(
        status,
        status === 'applied' ? now() : null,
        json(created),
        settle('applied'),
        now(),
        proposal.id,
      );
      const issueIds = parse(proposal.issues_json ?? 'null');
      const written = parse(proposal.applied_json) ?? [];
      const user = parse(item.user_json);
      if (status === 'applied' && issueIds?.length && user)
        markApplied(store, issueIds, { recordIds: new Set(written.map(i => changes[i]?.recordId).filter(Boolean)), proposalId: proposal.id, user });
    } else {
      const error = parse(item.error_json) ?? {};
      const refused = item.status === 'conflict' || nothingWritten(error);
      // Refused as a whole: its rows are to apply again.
      const rows = refused && last ? changes.map(c => (c.applied === last.n ? (({ applied: _, ...rest }) => rest)(c) : c)) : changes;
      db.prepare('UPDATE ai_proposals SET status = ?, last_error_json = ?, changes_json = ?, applied_json = ?, applies_json = ? WHERE id = ?').run(
        refused ? 'pending' : 'needs_review',
        json(lastErrorOf(error)),
        json(rows),
        refused && last ? json(appliedIndexes(rows)) : (proposal.applied_json ?? null),
        settle(refused ? 'refused' : 'needs_review'),
        proposal.id,
      );
      if (refused) void readAgain(error.details?.items ?? []).catch(() => {});
    }
    changed(proposal.owner_id);
  }
  if (!inWorker)
    store.outbox?.watch(item => {
      if (item.kind === 'proposal') queuedSettled(item);
    });
  // Settled while this was not listening (a restart): settled once the assistant is set up.
  if (!inWorker) setImmediate(() => {
    try {
      for (const p of db.prepare("SELECT id FROM ai_proposals WHERE status = 'queued'").all()) {
        const item = db.prepare("SELECT * FROM outbox WHERE kind = 'proposal' AND ref = ? ORDER BY rowid DESC LIMIT 1").get(p.id);
        if (item && ['done', 'conflict', 'failed'].includes(item.status)) queuedSettled(item);
      }
    } catch {
      /* The database is closing (tests). */
    }
  });

  /** The rows of a refused save where someone else changed a cell: read from the sheet again (as the sheet hook does). */
  async function readAgain(items) {
    const bySheet = new Map();
    for (const item of items) {
      if (item.code !== 'EXTERNAL_CONFLICT' || !item.id) continue;
      const record = store.getRecord(item.id);
      if (record && !record.missing && record.row > 0) bySheet.set(record.sheet, [...(bySheet.get(record.sheet) ?? []), record.row]);
    }
    for (const [sheet, rows] of bySheet)
      try {
        const out = await store.refreshRows?.(sheet, rows);
        if (out?.needsSync) await store.sync({ sheets: [sheet] });
      } catch (e) {
        console.error('Proposal rows read again:', e.message);
      }
  }

  /**
   * The sheet row a new row goes into, whose formulas it keeps: its Insectary ID's pre-made row in
   * Insectary_data, else the sheet's next pre-made row after its last row in use (`k`: the
   * how-manieth new row of its sheet, as the save places them). Null when there is none yet.
   */
  function premadeRecordOf(change, k = 0) {
    if (change.sheet === 'Insectary_data') {
      const place = change.values?.Insectary_ID ? insectaryIdRow(store, change.values.Insectary_ID) : null;
      if (place && !place.ahead) return store.getRecordBySheetRow('Insectary_data', place.row);
      // Past the pre-made rows (made when it is applied, as the last one): the last row's formulas, without its values.
      const last = db
        .prepare("SELECT id FROM records WHERE sheet='Insectary_data' AND missing=0 AND row_num<2000000000 ORDER BY row_num DESC LIMIT 1")
        .get();
      const template = last ? store.getRecord(last.id) : null;
      return template?.formulas && Object.keys(template.formulas).length ? { ...template, values: {} } : null;
    }
    const next = db
      .prepare('SELECT id FROM records WHERE sheet=? AND missing=0 AND observed=0 AND row_num=?')
      .get(change.sheet, nextFreeRow(change.sheet) + k);
    return next ? store.getRecord(next.id) : null;
  }

  /** What the formula cells of a proposal row will give ({ gives, fallback }, server/formula-gives.mjs). */
  function rowFormulaGives(change, target, session = formulaReader.session()) {
    if (!target || (!Object.keys(target.formulas ?? {}).length && !change.formulaCells?.length)) return { gives: {}, fallback: [] };
    // A record no longer at a sheet row (a sync moved it aside): its formulas cannot be read there.
    const header = moduleMap.get(change.sheet)?.headerRow ?? 1;
    if (!(target.row > header && target.row < 2_000_000_000)) return { gives: {}, fallback: Object.keys(target.formulas ?? {}) };
    // A new row writes into its pre-made row: its ID formula stays, the rest is the proposal's.
    // The formulas the proposal writes (formulaCells) are the row's from now on, evaluated with the rest.
    const written = Object.fromEntries((change.formulaCells ?? []).map(f => [f, change.values[f]]));
    const formulas = {
      ...(change.create && change.sheet === 'Insectary_data'
        ? Object.fromEntries(Object.entries(target.formulas ?? {}).filter(([f]) => f !== 'Insectary_ID'))
        : target.formulas),
      ...written,
    };
    const values = Object.fromEntries(
      Object.entries(change.values ?? {}).filter(([f]) => !(change.create && f === 'Insectary_ID') && !(f in written)),
    );
    try {
      return formulaReader.rowGives({
        sheet: change.sheet,
        record: { ...target, formulas },
        values,
        all: !!change.create,
        force: Object.keys(written),
        ctx: session,
      });
    } catch (e) {
      console.error('Formula gives:', e.message);
      return { gives: {}, fallback: [] };
    }
  }

  /**
   * A proposal as the review table shows it: each row with the current values of
   * the changed columns, and of the columns its sheet's table always shows
   * (`shownColumns`, see reviewColumns in server/notebook.mjs). New rows have no
   * current values (and, once written, their row).
   * `row` is its ai_proposals row: its rows as last revised, revision, status.
   * A pending one also gives what the table needs to edit it: every current value
   * of the edited rows (columns can be added), their formula columns, and those
   * of the pre-made rows new rows go into.
   *
   * Its rows go in the sheet's order (inSheetOrder). A notebook page's proposal
   * shows the whole page: the lines with nothing to write as grey context rows
   * (never written), lines not found or crossed out as a placeholder with the
   * line as written, a line the save would refuse with its reason; each row
   * with its photo and line. Rows added later take the line of the same ID.
   *
   * Sent lean (slow connections): an edited row's values once (rowValues while
   * pending, `current` after), a sheet's formula columns once (`sheetFormulas`;
   * a row lists its own only when they differ), the cells' hints once
   * (`hintTable`; a row gives their index).
   */
  function proposalView(proposal, row) {
    const created = parse(row?.created_json ?? 'null') ?? {};
    // Each row as the sheet has its record now (one a sync replaced: the record at its row with its label).
    const changes = ((row?.changes_json && parse(row.changes_json)) || proposal.changes).map(c => withCurrentRecord(c, created));
    const status = row?.status ?? proposal.status;
    const open = status === 'pending';
    // A butterfly the row would leave preserved without CAM or tube: those cells are marked (and shown) until filled.
    const warned = changes.map(c => {
      const sample = open && !c.applied ? proposalSampleWarnings(c, c.create ? null : store.getRecord(c.recordId)) : null;
      // A rack deposit's row moving its tube onto another tube's well (carryRows): marked on that cell.
      return c.rackWarnings && open ? { ...sample, ...c.rackWarnings } : sample;
    });
    // What the checks (Revisión) say about its rows' cells, once they are found (never waited for here).
    const issues = open ? issuesByRecord(store, { ready: true }) : null;
    const checked = changes.map(c => {
      const found = Object.entries(rowIssues(issues, c)).filter(([f]) => !!moduleMap.get(c.sheet)?.fields.some(x => x.key === f));
      return found.length ? Object.fromEntries(found) : null;
    });
    const fields = [
      ...new Set(
        changes.flatMap((c, i) => [
          ...Object.keys(c.values),
          ...Object.keys(c.personEdits ?? {}),
          ...Object.keys(c.unreadable ?? {}),
          ...Object.keys(warned[i] ?? {}),
          ...Object.keys(checked[i] ?? {}),
        ]),
      ),
    ];
    const locked = (sheet, keys) => keys.filter(f => !TYPED_OVER_FORMULA[sheet]?.has(f) && !isSumField(sheet, f));
    const page = parse(row?.page_json ?? 'null');
    const view = parse(row?.view_json ?? 'null');
    // In the sheet's order, a notebook page's lines too (its photos come in any order); the rows between them for context.
    const paged = page?.lines?.length ? page : null;
    const { rows, outOfOrder } = inSheetOrder(paged ? pageRows(changes, page) : changes.map((change, index) => ({ change, index, line: null })), {
      created,
      open,
      page: paged,
      view,
    });
    // A notebook page's proposal (its page, or a reason "Cuaderno Emergidos (Insectary_data): …"): the table
    // shows the notebook's columns first, in the order it writes them.
    const reason = row?.reason ?? proposal.reason ?? '';
    const named = /^Cuaderno (.+?) \(([^)]*)\)/.exec(reason);
    const namedKind = named ? kindByLabel(named[1]) : null;
    const kindId = page?.lines?.length ? page.kind : namedKind && KINDS[namedKind].sheet === named[2] ? namedKind : undefined;
    // Photos also on a proposal made before pages were kept (given later with update_proposal).
    // A short tag of which photos, in the photos' addresses (other photos at the same place show at once), and their notes.
    const { photos: photoCount, photoKey, photoNotes } = photoPage(page?.photos);
    const notebook =
      (kindId && (KINDS[kindId] || page?.lines?.length)) || photoCount
        ? {
            kind: kindId ?? '',
            sheet: page?.lines?.length ? page.sheet : (KINDS[kindId]?.sheet ?? changes[0]?.sheet ?? null),
            columns: KINDS[kindId]?.fields ?? [],
            keys: KINDS[kindId]?.keys ?? [],
            photos: photoCount,
            ...(photoKey ? { photoKey } : {}),
            ...(photoNotes ? { photoNotes } : {}),
          }
        : null;
    const sheets = [...new Set(rows.map(r => r.change.sheet))];
    // The columns each sheet's table shows whatever the proposal changes (a notebook's, the rest up to its
    // notes), or those the assistant's view names first (or only); the Notebook view's columns of a sheet
    // without a notebook page (Collection_data).
    const shownColumns = Object.fromEntries(
      sheets.map(s => {
        const mod = moduleMap.get(s);
        const kind = notebook?.sheet === s ? notebook.kind : null;
        const hidden = [...(HIDDEN_COLUMNS[s] ?? [])];
        const shown = viewColumns(s, reviewColumns(s, mod?.fields.map(f => f.key) ?? [], mod?.identityFields ?? [], kind), view);
        return [s, { ...shown, ...(hidden.length ? { hidden } : {}), ...(NOTEBOOK_COLUMNS[s] ? { notebook: NOTEBOOK_COLUMNS[s] } : {}) }];
      }),
    );
    const typeOf = f =>
      sheets.map(s => moduleMap.get(s)?.fields.find(x => x.key === f)?.type).find(Boolean) ?? 'text';
    const newRowFormulas = open
      ? Object.fromEntries(
          sheets
            .filter(s => changes.some(c => c.create && c.sheet === s))
            .map(s => {
              // The pre-made row's formulas, and the columns' usual ones the save writes in rows of their kind.
              const usual = changes.filter(c => c.create && c.sheet === s).flatMap(c => [...newRowPatternFields(store, s, c.values ?? {})]);
              return [s, locked(s, [...new Set([...createFormulaFields(s), ...usual])])];
            }),
        )
      : {};
    // What the row's formula cells will give once its values are written (shown, never written).
    const formulaSession = formulaReader.session();
    // New rows go into consecutive rows after their sheet's last one: each is worked out at its own
    // row, a formula reading the row above (Data_entry_order) seeing the new row before it.
    const newRowGives = new Map();
    {
      const added = new Map();
      const session = formulaReader.session({
        overlay: (sheet, row, field) => {
          const r = added.get(`${sheet}\u0000${row}`);
          return r ? (field in r.values ? r.values[field] : (r.gives[field] ?? null)) : undefined;
        },
      });
      const nth = new Map();
      for (const c of changes) {
        if (!c.create || c.context || c.placeholder || c.gap) continue;
        const k = nth.get(c.sheet) ?? 0;
        nth.set(c.sheet, k + 1);
        const target = newRowTarget(c, k);
        const result = rowFormulaGives(c, target, session);
        newRowGives.set(c, { target, ...result });
        if (target) added.set(`${c.sheet}\u0000${target.row}`, { values: c.values ?? {}, gives: result.gives });
      }
    }
    const hintTable = [];
    const hintIndex = new Map();
    const hintOf = h => {
      const lean = h?.msg ? { msg: h.msg } : { text: clip(h?.text, 300) };
      const key = json(lean);
      if (!hintIndex.has(key)) hintIndex.set(key, hintTable.push(lean) - 1);
      return hintIndex.get(key);
    };
    // The rows in use holding the Insectary IDs of its new rows (taken meanwhile), read once.
    const inUse = open ? takenRows(store, changes) : new Map();
    const editOf = open ? editsOf(changes, row?.created_at, inUse) : undefined;
    /** The version of each row's sheet row as read now (the list's stamp of the sheet). */
    const versions = [];
    const out = rows.map(({ change, index, line, outOfOrder: after, place }) => {
      const recordId = change.create ? (created[change.clientId] ?? null) : change.recordId;
      const record = recordId ? store.getRecord(recordId) : null;
      versions.push(record?.version ?? null);
      // Not needed by the table: what the sheet had when it was drafted, the version the save checks.
      const { before, expectedVersion, hints, formulaGives, sheetEdits, aiEdits, aiNote, aiAdded, ...rest } = change;
      const view = {
        ...rest,
        key: change.key ?? rowKey(change),
        recordId,
        index,
        row: record?.row ?? change.row,
        label: change.label || record?.label || '',
        ...(index >= 0 && warned[index] ? { warnings: warned[index] } : {}),
      };
      // A formula the row's cell holds and the proposal replaces: shown with the new one.
      if (change.formulaCells?.length) {
        const old = Object.fromEntries(change.formulaCells.filter(f => before?.[f]?.formula).map(f => [f, before[f].formula]));
        if (Object.keys(old).length) view.oldFormulas = old;
        const notes = formulaNotesOf(change);
        if (Object.keys(notes).length)
          view.formulaNotes = Object.fromEntries(Object.entries(notes).map(([f, list]) => [f, list.map(formulaNoteMsg)]));
      }
      if (hints && Object.keys(hints).length) view.hints = Object.fromEntries(Object.entries(hints).map(([f, h]) => [f, hintOf(h)]));
      if (index >= 0 && checked[index])
        view.checks = Object.fromEntries(
          Object.entries(checked[index]).map(([f, list]) => [f, list.map(i => hintOf({ text: i.problem, msg: i.problemMsg }))]),
        );
      if (line) view.page = pageLine(line, index < 0 || !!change.context);
      // A row not written yet: where it will go in the sheet (x.5: inserted below row x).
      if (view.row == null && place != null) view.place = place;
      // Before the previous line of its photo in the sheet: the notebook goes the other way here.
      if (after) view.outOfOrder = after;
      if (change.placeholder) return view;
      // Dead in the sheet already, or dying through this proposal: marked on its ID.
      Object.assign(view, deathMark(change, record, open));
      // Cells edited in the sheet since they were read (or the pre-made row taken): told apart in the table.
      if (open && !change.context && !change.applied) Object.assign(view, sheetState(change, row?.created_at, inUse, editOf));
      // The rest of the row, for columns the person adds to the table (and its formula columns).
      if (open && !change.create) {
        view.rowValues = Object.fromEntries(
          Object.keys(record?.values ?? {})
            .map(f => [f, shownValue(record, f)])
            .filter(([, v]) => v !== null && v !== ''),
        );
        view.formulas = locked(change.sheet, Object.keys(record?.formulas ?? {}));
      } else if (!change.create) {
        // The changed columns, and the non-empty ones of those the table always shows.
        const shown = (shownColumns[change.sheet]?.fields ?? []).filter(f => !fields.includes(f));
        view.current = Object.fromEntries([
          ...fields.map(f => [f, shownValue(record, f)]),
          ...shown.map(f => [f, shownValue(record, f)]).filter(([, v]) => v !== null && v !== ''),
        ]);
      }
      // The row's formula cells its values reach, with what they will give (a new row: all of its pre-made
      // row's); beside a species typed over its formula too, so the table can tell when the person types the
      // formula's own. Those that cannot be evaluated keep the sheet's value, marked (formulaFallback).
      if (!change.context && !change.gap) {
        const worked = change.create ? newRowGives.get(change) : null;
        const target = change.create ? (worked?.target ?? newRowTarget(change)) : record;
        const { gives: all, fallback } = worked ?? rowFormulaGives(change, target, formulaSession);
        // A new row's columns the app's account cannot write (Data_entry_order…): left to the sheet, never shown as computed.
        const locked =
          open && change.create
            ? protectedFields(
                db,
                change.sheet,
                target?.row ?? 1_000_000,
                sheetColumns(change.sheet),
              )
            : null;
        const gives = locked?.size ? Object.fromEntries(Object.entries(all).filter(([f]) => !locked.has(f))) : all;
        if (locked?.size) {
          const cells = [...locked].filter(f => !(f in change.values) && (f in all || newRowFormulas[change.sheet]?.includes(f)));
          if (cells.length) view.protectedCells = cells;
        }
        const shown = Object.entries(gives).filter(([f, v]) =>
          change.formulaCells?.includes(f)
            ? true
            : f in change.values
            ? (TYPED_OVER_FORMULA[change.sheet]?.has(f) || !!change.replaceFormula?.includes(f)) && !isNone(v)
            : change.create
              ? v !== null && v !== ''
              : !sameResult(v, shownValue(record, f)),
        );
        if (shown.length) view.formulaGives = Object.fromEntries(shown);
        if (fallback.length) view.formulaFallback = fallback;
      }
      return view;
    });
    repeatsOf(out);
    // What the formulas it writes cost the workbook's recalculation, said above the table (pending only).
    const formulaCost = open && changes.some(c => c.formulaCells?.length) ? proposalFormulaCost(store, changes) : null;
    // A sheet's formula columns once: a row lists its own only when they differ.
    const sheetFormulas = {};
    for (const sheet of sheets) {
      const counts = new Map();
      for (const c of out) if (c.sheet === sheet && c.formulas) counts.set(json(c.formulas), (counts.get(json(c.formulas)) ?? 0) + 1);
      const common = [...counts].sort((a, b) => b[1] - a[1])[0]?.[0];
      if (common) sheetFormulas[sheet] = parse(common);
    }
    for (const c of out) if (c.formulas && json(c.formulas) === json(sheetFormulas[c.sheet] ?? null)) delete c.formulas;
    // The sheet's rows as the table shows them (the list keeps a proposal whose revision and rows are as they were).
    const sheetStamp = open
      ? createHash('sha1')
          .update(json(out.map((c, i) => [versions[i], c.row ?? null, c.sheetChanged ?? null, c.rowTaken ?? null])))
          .digest('base64url')
          .slice(0, 12)
      : undefined;
    return {
      ...proposal,
      status,
      ...(sheetStamp ? { sheetStamp } : {}),
      revision: row?.revision ?? 1,
      updatedAt: row?.updated_at ?? null,
      lastBy: row?.last_by ?? null,
      appliedAt: row?.applied_at ?? null,
      applied: parse(row?.applied_json ?? 'null'),
      // Each «Aplicar» (one sheet's rows, or all): when, who, how many rows, how it went.
      ...(row?.applies_json ? { applies: parse(row.applies_json) } : {}),
      sheets,
      fields,
      types: Object.fromEntries(fields.map(f => [f, typeOf(f)])),
      newRowFormulas,
      shownColumns,
      // Why its last apply failed (still pending when nothing was written).
      ...(row?.last_error_json ? { lastError: parse(row.last_error_json) } : {}),
      // The same rows in another pending proposal (anyone's): said above the table.
      ...(open && row?.id ? (overlaps => (overlaps.length ? { overlaps } : {}))(overlapsOfRow(row)) : {}),
      ...(Object.keys(sheetFormulas).length ? { sheetFormulas } : {}),
      ...(hintTable.length ? { hintTable } : {}),
      ...(notebook ? { page: notebook } : {}),
      // A rack deposit (server/rack-deposit.mjs): its racks as grids, their fields and its files, beside the rows.
      // Whether the app can write its sheet is read as it is now (the protection noted at the last sync), not as saved.
      ...(page?.deposit ? { deposit: { ...page.deposit, protected: depositLocked(page.deposit.sheet) } } : {}),
      ...(outOfOrder.length ? { outOfOrder: outOfOrder.map(({ key, ...o }) => o) } : {}),
      ...(formulaCost ? { formulaCost } : {}),
      changes: out,
    };
  }

  /**
   * A proposal's rows ({ change, index, line }, from pageRows for a notebook
   * page) as the sheet has them, so the person reads the table beside the sheet
   * and from its oldest rows to the newest, whatever order a page's photos came
   * in: by sheet (a page's first), then by row number; a new Insectary_data row
   * where it will be written (the pre-made row of its ID, or below its ID's rows
   * for a suffixed one), as a page line not found; rows without a place after
   * them (a page's in ID order). While pending, the sheet's rows between two of
   * them that it leaves alone come in as context rows (`gap`: never written, not
   * editable; index < 0, as a page line without a row), as the view says (by
   * default when they are few, and not on a notebook page: see proposal-view.mjs).
   */
  function inSheetOrder(rows, { created, open, page = null, view = null }) {
    // Where each row stands: its sheet row; a new Insectary_data row (or a page line not found), where its ID goes.
    const idOf = c => String((c.create ? c.values?.Insectary_ID : c.label) ?? '').trim().toUpperCase();
    const unwritten = c => c.sheet === 'Insectary_data' && (c.create ? !created[c.clientId] : c.placeholder);
    const places = insectaryIdPlaces(store, rows.filter(r => unwritten(r.change)).map(r => idOf(r.change)));
    const placeOf = c => {
      const recordId = c.create ? (created[c.clientId] ?? null) : c.recordId;
      // A row no longer in the sheet (deleted, or the sheet read again without it) has no place: after the others.
      const record = recordId ? store.getRecord(recordId) : null;
      if (record && (record.missing || !(record.row > 0))) return null;
      const row = record?.row ?? (c.create || c.placeholder ? null : c.row);
      if (row != null) return row;
      const place = unwritten(c) ? places.get(idOf(c)) : null;
      return place ? place.row + (place.below ? 0.5 : 0) : null;
    };
    const placed = rows.map((r, order) => ({ ...r, order, at: placeOf(r.change) }));
    const byPlace = (a, b) =>
      (a.at ?? 0) - (b.at ?? 0) || (a.line?.photo ?? 0) - (b.line?.photo ?? 0) || (a.line?.n ?? 0) - (b.line?.n ?? 0) || a.order - b.order;
    let sorted;
    if (page) {
      // A page: by sheet (its own first), then by row; the rows without a place after them, in ID order; the
      // rows off the page with the same slip as a line (sameErrorAs, a table of their own) last.
      const sheets = [...new Set([page.sheet, ...rows.map(r => r.change.sheet)])];
      const ids = new Intl.Collator('en', { numeric: true, sensitivity: 'base' });
      const near = r => (r.change.sameErrorAs !== undefined ? 1 : 0);
      sorted = [...placed].sort(
        (a, b) =>
          near(a) - near(b) ||
          sheets.indexOf(a.change.sheet) - sheets.indexOf(b.change.sheet) ||
          (a.at == null) - (b.at == null) ||
          (a.at == null ? ids.compare(String(a.change.label ?? ''), String(b.change.label ?? '')) : 0) ||
          byPlace(a, b),
      );
    } else {
      // Any other proposal: its rows with a place take, sheet by sheet, the places such rows have in its list,
      // by row number; the others (new rows without one) stay where they are.
      const queues = new Map();
      for (const r of placed) if (r.at != null) queues.set(r.change.sheet, [...(queues.get(r.change.sheet) ?? []), r]);
      for (const list of queues.values()) list.sort(byPlace);
      sorted = placed.map(r => (r.at == null ? r : queues.get(r.change.sheet).shift()));
    }
    // The sheet's rows between two of them with a place in the same sheet (before the second), counted first.
    const last = new Map();
    const pairs = sorted.flatMap((r, i) => {
      if (r.at == null) return [];
      const prev = last.get(r.change.sheet);
      last.set(r.change.sheet, r);
      return prev ? [[i, Math.floor(prev.at) + 1, Math.ceil(r.at) - 1]] : [];
    });
    const between = pairs.reduce((n, [, from, to]) => n + Math.max(0, to - from + 1), 0);
    const writes = sorted.filter(r => r.index >= 0 && !r.change.context).length;
    const outOfOrder = page ? pageOrder(placed, page) : [];
    // (A row without its sheet row yet keeps where it goes: the table tells the rows that are not continuous.)
    const out = sorted.map(({ at, order, ...r }) => (at != null && r.change.row == null ? { ...r, place: at } : r));
    if (!open || !between || !showBetween(view, { paged: !!page, between, rows: writes })) return { rows: out, outOfOrder };
    const shown = new Set(out.map(r => r.change.recordId).filter(Boolean));
    const at = new Map(pairs.map(([i, from, to]) => [i, [from, to]]));
    let room = BETWEEN_ROWS;
    let next = Math.min(0, ...out.map(r => r.index));
    const withGaps = out.flatMap((r, i) => {
      const gap = at.get(i);
      if (!gap || gap[1] - gap[0] + 1 > room) return [r];
      const rows = [];
      for (let n = gap[0]; n <= gap[1]; n++) {
        const record = store.getRecordBySheetRow(r.change.sheet, n);
        if (!record || record.missing || shown.has(record.id)) continue;
        room--;
        rows.push({
          index: --next,
          line: null,
          change: {
            key: `gap:${record.id}`,
            context: true,
            gap: true,
            recordId: record.id,
            sheet: r.change.sheet,
            row: record.row,
            label: record.label || '',
            values: {},
            note: '',
          },
        });
      }
      return [...rows, r];
    });
    return { rows: withGaps, outOfOrder };
  }

  /**
   * The sheet's rows `from`–`to` of one of the proposal's sheets, as they are
   * now, for the table to show where a marker stands for rows it does not show
   * (read-only, never written): each with its row, ID and the values the table
   * can show (shownValue, the hidden columns left out), up to PEEK_ROWS of them;
   * `rest` gives the rows after those when there are more.
   */
  function sheetRows(proposal, query) {
    const sheet = String(query.sheet ?? '');
    const from = Number(query.from);
    const to = Number(query.to);
    if (!Number.isInteger(from) || !Number.isInteger(to) || from < 1 || to < from)
      return bad(400, 'invalid_range', 'from and to: rows, from <= to.');
    const table = parse(proposal.table_json ?? 'null');
    const sheets = new Set([
      ...(parse(proposal.changes_json) ?? []).map(c => c.sheet),
      table?.sheet,
      parse(proposal.page_json ?? 'null')?.sheet,
    ]);
    if (!sheets.has(sheet) || !moduleMap.has(sheet)) return bad(404, 'not_found', 'The proposal has no such sheet.');
    // A show_rows table may name a column the proposals leave out: it shows it.
    const named = new Set(table?.columns ?? []);
    const hidden = f => HIDDEN_COLUMNS[sheet]?.has(f) && !named.has(f);
    const last = Math.min(to, from + PEEK_ROWS - 1);
    const rows = [];
    for (let n = from; n <= last; n++) {
      const record = store.getRecordBySheetRow(sheet, n);
      if (!record || record.missing) continue;
      const values = Object.fromEntries(
        Object.keys(record.values ?? {})
          .filter(f => !hidden(f))
          .map(f => [f, shownValue(record, f)])
          .filter(([, v]) => v !== null && v !== ''),
      );
      rows.push({ recordId: record.id, row: record.row, label: record.label || '', values });
    }
    const rest = last < to ? { rest: { from: last + 1, to } } : {};
    return { status: 200, body: { sheet, from, to: last, rows, ...rest } };
  }

  /**
   * The table's Insectary_data rows whose ID is a repeat (A0E.1: the same ID
   * written on a second butterfly), marked `repeatOf`: { id: its base ID, row of
   * that ID and whether it is still an empty pre-made row, above: the ID of the
   * sheet row just above the repeat }, so the table can say why its row is not
   * with the series.
   */
  function repeatsOf(rows) {
    const idOf = v => String(v.label || (v.create ? v.values?.Insectary_ID : '') || '').trim();
    const repeats = rows.filter(v => v.sheet === 'Insectary_data' && !v.gap && suffixedId(idOf(v)));
    if (!repeats.length) return;
    const bases = insectaryBaseRows(
      store,
      repeats.map(v => suffixedId(idOf(v)).base),
    );
    for (const v of repeats) {
      const base = suffixedId(idOf(v)).base;
      const found = bases.get(base);
      const at = v.row ?? v.place ?? null;
      const above = at == null ? null : store.getRecordBySheetRow('Insectary_data', Number.isInteger(at) ? at - 1 : Math.floor(at));
      v.repeatOf = {
        id: base,
        ...(found ? { row: found.row, ...(found.empty ? { empty: true } : {}) } : {}),
        ...(above && !above.missing && above.label ? { above: above.label } : {}),
      };
    }
  }

  /** A notebook page's proposal: its lines whose sheet rows go another way than the page (pageOrder), for the tools. */
  function orderDiffers(proposal) {
    const page = parse(proposal?.page_json ?? 'null');
    if (!page?.lines?.length) return {};
    const created = parse(proposal.created_json ?? 'null') ?? {};
    const { outOfOrder } = inSheetOrder(pageRows(parse(proposal.changes_json) ?? [], page), { created, open: false, page });
    return outOfOrder.length
      ? {
          orderDiffers: outOfOrder.map(({ key, ...o }) => o),
          orderNote:
            "Within a photo, each of these lines comes after `after` on the page but before it in the sheet (the table marks them): an ID may be misread, or the page was written out of order. Check them and tell the person.",
        }
      : {};
  }

  /**
   * The page's lines whose sheet rows go another way than the notebook: within
   * each photo (the photos come in any order), walking its lines top to bottom,
   * a line whose row (a new row's, where it will be written) comes before the
   * previous line's. Lines without a sheet row (not found, crossed out) are
   * skipped. Each as { photo, line, id, key, after: { line, id } }; the row is
   * marked too (`outOfOrder` on its { change, index, line }).
   */
  function pageOrder(placed, page) {
    const lines = placed
      .filter(r => r.line && r.at != null && !r.change.placeholder && r.change.sheet === page.sheet && r.change.sameErrorAs === undefined)
      .sort((a, b) => (a.line.photo ?? 0) - (b.line.photo ?? 0) || a.line.n - b.line.n);
    const out = [];
    for (const [i, r] of lines.entries()) {
      const prev = lines[i - 1];
      if (!prev || (prev.line.photo ?? 0) !== (r.line.photo ?? 0) || r.at >= prev.at) continue;
      r.outOfOrder = { line: prev.line.n, id: prev.change.label || prev.line.id || '' };
      out.push({ photo: r.line.photo ?? 0, line: r.line.n, id: r.change.label || r.line.id || '', key: r.change.key ?? rowKey(r.change), after: r.outOfOrder });
    }
    return out;
  }

  /**
   * A proposal's rows with the page they were read from: { change, index, line },
   * plus a row for each line without one (index < 0): the sheet's row as it is
   * (context), or the line as written (placeholder). inSheetOrder sorts them.
   */
  function pageRows(changes, page) {
    const rows = changes.map((change, index) => ({ change, index, line: null }));
    if (!page?.lines?.length) return rows;
    const idKey = v => String(v ?? '').replace(/\s+/g, '').toUpperCase();
    const lineOf = new Map(page.lines.map(l => [l.n, l]));
    const byRecord = new Map(page.lines.filter(l => l.recordId).map(l => [l.recordId, l]));
    const byId = new Map(page.lines.filter(l => l.id).map(l => [idKey(l.id), l]));
    // A row added by hand for a repeated ID (A3E.1, the line read A3E) takes its base ID's line.
    const baseKey = v => {
      const parsed = suffixedId(idKey(v));
      return parsed ? parsed.base : null;
    };
    for (const r of rows) {
      const c = r.change;
      const id = c.label || (c.create ? c.values?.Insectary_ID : '') || '';
      r.line =
        (c.sheet === page.sheet && Number.isInteger(c.line) ? lineOf.get(c.line) : null) ??
        (c.recordId ? byRecord.get(c.recordId) : null) ??
        (id ? byId.get(idKey(id)) : null) ??
        (id && c.sheet === page.sheet && c.sameErrorAs === undefined && baseKey(id) ? byId.get(baseKey(id)) : null) ??
        null;
    }
    const covered = new Set(rows.filter(r => r.line && r.change.sheet === page.sheet).map(r => r.line.n));
    const keys = new Set(changes.map(rowKey));
    let synthetic = 0;
    for (const l of page.lines) {
      if (covered.has(l.n)) continue;
      const record = l.recordId && !keys.has(l.recordId) ? store.getRecord(l.recordId) : null;
      const live = record && !record.missing && record.sheet === page.sheet;
      if (live) keys.add(record.id);
      rows.push({
        index: -++synthetic,
        line: l,
        change: live
          ? { context: true, recordId: record.id, sheet: record.sheet, row: record.row, label: record.label, values: {}, note: '', line: l.n }
          : {
              context: true,
              placeholder: true,
              key: `line:${l.photo ?? 0}:${l.n}`,
              recordId: null,
              sheet: page.sheet,
              row: null,
              label: l.id ?? '',
              values: {},
              note: '',
              line: l.n,
            },
      });
    }
    return rows;
  }

  /**
   * The rows of a proposal plus the page lines shown as the sheet has them that
   * the person typed in (`keys`): such a line becomes a row of the proposal
   * (context until it has a value), as a context row from match_notebook.
   */
  function withPageRows(changes, page, keys) {
    if (!page?.lines?.length) return changes;
    const known = new Set(changes.map(rowKey));
    const out = [...changes];
    for (const key of new Set(keys)) {
      if (known.has(key)) continue;
      const line = page.lines.find(l => l.recordId === key);
      const record = line && store.getRecord(key);
      if (!record || record.missing || record.sheet !== page.sheet) continue;
      known.add(key);
      out.push({
        context: true,
        recordId: record.id,
        sheet: record.sheet,
        row: record.row,
        label: record.label,
        expectedVersion: record.version,
        before: {},
        values: {},
        replaceFormula: [],
        note: clip(`Línea ${line.n}: «${line.raw}»`, 300),
        line: line.n,
      });
    }
    return out;
  }

  /** Where a row is on the page; `alone`: a line without a row of its own (as written, with its state). */
  function pageLine(line, alone) {
    return {
      photo: line.photo ?? 0,
      line: line.n,
      ...(alone
        ? {
            raw: line.raw,
            status: line.status,
            ...(line.error ? { error: line.error } : {}),
            ...(line.message ? { message: line.message } : {}),
            ...(line.near ? { near: line.near } : {}),
          }
        : {}),
    };
  }

  /*
   * Live list of proposals for the Asistente tab: a revision per person that
   * changes whenever one of their proposals is added, applied or discarded, and
   * requests that wait (long polling) until it changes. A change made by a
   * page's own edit in the table (`page`, sent by lib/api.ts) does not wake that
   * page: the edit's answer brought it the proposal already.
   */
  const boot = randomUUID().slice(0, 8);
  const revisions = new Map();
  const waiters = new Map();
  /** Per person, the page whose own edit each recent revision was (null: anyone else's change). */
  const editors = new Map();
  /** A page's revision names whose list it is: a page that moves to another person's chat starts again. */
  const tagOf = ownerId => createHash('sha1').update(String(ownerId)).digest('base64url').slice(0, 6);
  const revisionOf = ownerId => `${boot}.${tagOf(ownerId)}.${revisions.get(ownerId) ?? 0}`;
  /** In a worker: the changes to tell the app, sent once the work that made them is written. */
  const told = new Map();
  function changed(ownerId, page = null) {
    if (inWorker) {
      if (!told.size)
        queueMicrotask(() => {
          const list = [...told.values()];
          told.clear();
          for (const c of list) onChanged?.(c.ownerId, c.page);
        });
      const key = `${ownerId}\u0000${page ?? ''}`;
      if (!told.has(key)) told.set(key, { ownerId, page });
      return;
    }
    const n = (revisions.get(ownerId) ?? 0) + 1;
    revisions.set(ownerId, n);
    const by = editors.get(ownerId) ?? editors.set(ownerId, new Map()).get(ownerId);
    by.set(n, page);
    if (by.size > 50) by.delete(by.keys().next().value);
    for (const wake of [...(waiters.get(ownerId) ?? [])]) if (!page || wake.page !== page) wake();
  }
  // A row of a pending proposal (or of a table shown) saved to the local copy (edited in the sheet and read by a
  // sync or the sheet hook, or saved from the app): its owner's list changes, so the table shows the sheet's edits at once.
  if (!inWorker) store.watchRecords?.(rows => {
    const ids = new Set(rows.map(r => r.id));
    const insectary = rows.some(r => r.sheet === 'Insectary_data');
    let pending = [];
    try {
      pending = db.prepare("SELECT owner_id, changes_json, table_json FROM ai_proposals WHERE status IN ('pending', 'shown')").all();
    } catch {
      return; // the database is closing
    }
    const owners = new Set();
    for (const p of pending) {
      if (owners.has(p.owner_id)) continue;
      // A table shown (show_rows): one of its rows.
      if (p.table_json) {
        if ((parse(p.table_json)?.rows ?? []).some(id => ids.has(id))) owners.add(p.owner_id);
        continue;
      }
      const touches = c => (c.recordId && ids.has(c.recordId)) || (insectary && c.create && c.sheet === 'Insectary_data' && !!c.values?.Insectary_ID);
      if ((parse(p.changes_json) ?? []).some(touches)) owners.add(p.owner_id);
    }
    for (const ownerId of owners) changed(ownerId);
  });
  /** Whether a page holding revision `seen` has the list as it is: nothing changed since but its own edits. */
  function caughtUp(ownerId, seen, page) {
    if (seen === revisionOf(ownerId)) return true;
    const prefix = `${boot}.${tagOf(ownerId)}.`;
    const [from, to] = [Number(String(seen).slice(prefix.length)), revisions.get(ownerId) ?? 0];
    const by = editors.get(ownerId);
    if (!page || !by || !String(seen).startsWith(prefix) || !Number.isInteger(from) || from > to || to - from > 50) return false;
    for (let n = from + 1; n <= to; n++) if (by.get(n) !== page) return false;
    return true;
  }
  /** Waits for a change of the person's proposals, or until `moved()` says the chat to show changed (checked every 2 s, `config.followCheckMs`). */
  function waitForChange(ownerId, seen, ms, moved = null, page = null) {
    if (!caughtUp(ownerId, seen, page)) return Promise.resolve();
    return new Promise(resolve => {
      const list = waiters.get(ownerId) ?? waiters.set(ownerId, new Set()).get(ownerId);
      const wake = () => {
        clearTimeout(timer);
        clearInterval(watch);
        list.delete(wake);
        if (!list.size && waiters.get(ownerId) === list) waiters.delete(ownerId);
        resolve();
      };
      wake.page = page;
      const timer = setTimeout(wake, ms);
      const watch = moved ? setInterval(() => moved() && wake(), config.followCheckMs ?? 2000) : undefined;
      list.add(wake);
    });
  }

  // ------------------------------------------------------------ proposals by T3 chat
  const ago = (iso, ms) => new Date(Date.parse(iso) - ms).toISOString();
  /** The T3 chat of a tool call, if T3 has recorded the call already (by its tool-use id; Codex: the only chat answering). */
  function chatOfCall(context) {
    if (!t3) return null;
    const { toolUseId } = context.t3;
    const id = toolUseId ? t3.threadOfToolUse(toolUseId, ago(now(), 10 * 60_000)) : t3.onlyRunning(context.user.username);
    return id ? { id, title: t3.threads([id]).get(id)?.title ?? null } : null;
  }
  /**
   * A replaced page's move to the chat that read it again, when T3 had not recorded the call yet:
   * tried again for half a minute (first after `config.chatMoveDelayMs`).
   */
  function moveWhenKnown(id, toolUseId, ownerId, tries = 6) {
    const again = () => {
      const thread = t3?.threadOfToolUse(toolUseId, ago(now(), 10 * 60_000));
      if (!thread) return void (--tries > 0 && setTimeout(again, 5000).unref?.());
      const title = t3.threads([thread]).get(thread)?.title ?? null;
      const moved = db.prepare('UPDATE ai_proposals SET t3_thread = ?, t3_title = ? WHERE id = ? AND t3_thread IS NOT ?').run(thread, title, id, thread);
      if (moved.changes) changed(ownerId);
    };
    setTimeout(again, config.chatMoveDelayMs ?? 1000).unref?.();
  }
  /*
   * Proposals from T3 Code whose chat is not known yet (T3 had not recorded the
   * call, or they were made before chats were recorded) are linked when the
   * list is asked for: by tool-use id at once (before the answer), and by the
   * chats' tool results naming the proposal at most every 5 s per person,
   * without holding the answer up. Not found 10 minutes after it was made:
   * left as a proposal outside the chats.
   */
  const unlinked = (ownerId, withToolUse = false) =>
    db
      .prepare(
        `SELECT p.id, p.created_at, p.t3_tool_use FROM ai_proposals p JOIN ai_threads t ON t.id = p.thread_id
         WHERE p.owner_id = ? AND p.t3_thread IS NULL AND t.title = 'T3 Code'${withToolUse ? ' AND p.t3_tool_use IS NOT NULL' : ''}`,
      )
      .all(ownerId);
  function link(ownerId, found) {
    if (!found.size) return;
    const titles = t3.threads([...found.values()]);
    const set = db.prepare('UPDATE ai_proposals SET t3_thread = ?, t3_title = ? WHERE id = ? AND t3_thread IS NULL');
    for (const [id, thread] of found) set.run(thread, titles.get(thread)?.title ?? null, id);
    changed(ownerId);
  }
  function linkByToolUse(ownerId) {
    if (!t3) return;
    const found = new Map();
    for (const r of unlinked(ownerId, true)) {
      const id = t3.threadOfToolUse(r.t3_tool_use, ago(r.created_at, 10 * 60_000));
      if (id) found.set(r.id, id);
    }
    link(ownerId, found);
  }
  const scannedAt = new Map();
  async function linkByResult(ownerId) {
    if (!t3 || Date.now() - (scannedAt.get(ownerId) ?? 0) < 5000) return;
    scannedAt.set(ownerId, Date.now());
    const rows = unlinked(ownerId);
    if (!rows.length || !t3.available) return;
    const since = ago(rows.map(r => r.created_at).sort()[0], 10 * 60_000);
    link(ownerId, await t3.findProposals(rows.map(r => r.id), since));
    const none = db.prepare("UPDATE ai_proposals SET t3_thread = '' WHERE id = ? AND t3_thread IS NULL");
    for (const r of rows) if (Date.now() - Date.parse(r.created_at) > 10 * 60_000) none.run(r.id);
  }

  /**
   * The chat whose proposals the panel shows when it follows T3 ("auto"): the
   * one open in T3 now (the page's T3 frame says it, `seen`: a thread id,
   * 'draft' for a new chat or 'none' for no chat on screen; else guessed, see
   * t3chats.mjs), else the one most recently active (a message in it, or one
   * of its proposals changed; 'app' = the proposals made outside T3 chats),
   * else all of them (no T3 chats at all).
   */
  function followed(user, groups, seen = null) {
    if (seen && seen !== 'none') return { chat: seen, how: 'open' };
    const open = seen ? null : (t3?.open(user.username) ?? null);
    if (open) return { chat: open, how: 'open' };
    const latest = t3?.chatsOf(user.username, 1)[0];
    let best = latest ? { chat: latest.id, at: latest.lastUserAt ?? '' } : null;
    for (const g of groups.values()) if (!best || g.at > best.at) best = { chat: g.id, at: g.at };
    if (!best || (best.chat === 'app' && !latest && groups.size === 1)) return { chat: 'all', how: 'all' };
    return { chat: best.chat, how: 'recent' };
  }
  /** The chats with pending proposals or tables shown (the panel's chat selector), most recently changed first. */
  function chatGroups(ownerId) {
    const rows = db
      .prepare(
        "SELECT t3_thread, t3_title, status, coalesce(updated_at, created_at) at FROM ai_proposals WHERE owner_id = ? AND status IN ('pending', 'partial', 'applying', 'queued', 'shown')",
      )
      .all(ownerId);
    const groups = new Map();
    for (const r of rows) {
      const id = r.t3_thread || 'app';
      const g = groups.get(id) ?? groups.set(id, { id, title: r.t3_title ?? null, pending: 0, at: '' }).get(id);
      if (r.status !== 'shown') g.pending++;
      if (r.at > g.at) g.at = r.at;
    }
    return groups;
  }

  /** Cells of a proposal edited in the sheet, as apply_proposal reports them (a row whose pre-made row was taken: rowTaken). */
  const sheetList = cells =>
    cells.slice(0, 60).map(c => ({
      index: c.index,
      label: c.label,
      ...(c.row ? { row: c.row } : {}),
      ...(c.field ? { field: c.field, read: c.read, now: c.now } : { rowTaken: c.rowTaken?.row ?? true }),
    }));

  /** Unreadable cells still empty, as apply_proposal reports them (the person is asked for their values). */
  const unreadableList = cells =>
    cells.slice(0, 60).map(u => ({
      index: u.index,
      label: u.label,
      ...(u.row ? { row: u.row } : {}),
      field: u.field,
      ...(u.reason ? { reason: u.reason } : {}),
      ...(u.partial?.length ? { partial: u.partial } : {}),
    }));

  let toolNames = null;
  /** query: one read-only statement on the sheets' copy, its rows as text (server/query-tool.mjs). */
  async function queryCopy(args) {
    if (!queries) return { error: 'There is no copy of the sheets on this server: use find_records and count_records.' };
    const sql = String(args.sql ?? '');
    const problem = sqlProblem(sql);
    if (problem) return { error: problem, hint: QUERY_HINT };
    let out = await queries.run(sql, args.limit);
    if (out.missing) {
      // The first copy is still being made (a few seconds).
      await sheetsCopy.rebuild();
      out = await queries.run(sql, args.limit);
    }
    if (out.timeout && isRecursive(sql))
      return { error: out.error, hint: 'Check the recursive stop condition and bound the working set. Do not report partial counts.' };
    if (out.timeout)
      return { error: out.error, hint: 'Narrow it: filter on an ID column (they are indexed) or a sheet, join fewer tables, or count instead of listing. Do not report partial counts.' };
    // With the query's tables' columns listed, the hint's look-up is not needed. A table named like a tool: the tool.
    if (out.error) {
      const tools = toolsNamed(out.error, (toolNames ??= mcpTools().map(t => t.name)));
      return {
        error: `SQLite: ${out.error}`,
        ...(out.near ? { near: out.near } : {}),
        ...(tools.length ? { tools: `${tools.join(', ')}: a tool to call, not a table of the copy` } : {}),
        ...(out.tableColumns ? { columns: out.tableColumns } : { hint: out.hint ?? QUERY_HINT }),
      };
    }
    // The notes added after the rows (the manifest dates here, unknown keys in executeTool) count in the answer's size.
    const notes = withQueryNote('', sql, out.columns).length + withInputNotes('query', TOOL_SCHEMAS.get('query'), args, '').length;
    const budget = RESULT_BUDGET - 300 - notes;
    return withQueryNote(formatRows(out, { limit: args.limit, pending: sheetsCopy.status().pending, budget }), sql, out.columns);
  }

  /**
   * A tool call with the one input check of every tool (server/tool-input.mjs): keys the tool does not
   * know named with the closest it has, an empty input that fails told what it needs.
   */
  async function executeTool(name, args, context) {
    let out;
    try {
      out = await runTool(name, args, context);
    } catch (e) {
      out = { error: clip(e.message, 300) };
    }
    return withInputNotes(name, TOOL_SCHEMAS.get(name), args, out);
  }

  async function runTool(name, args, context) {
    if (name === 'query') return queryCopy(args);
    if (name === 'search_text') {
      // `text` and `q` are names chats guess for the query (failed calls in the 4 Nov eval): accept them.
      const query = clip(args.query ?? args.text ?? args.q, 100).trim();
      if (!query) return { error: 'search_text needs `query`: the text to find' };
      const module = clip(args.module, 100) || null;
      if (module && !moduleMap.has(module)) return { error: `Unknown sheet ${module}; the sheets: ${[...moduleMap.keys()].join(', ')}` };
      const limit = Math.min(Math.max(Math.trunc(Number(args.limit)) || 5, 1), 12);
      const offset = Math.max(Math.trunc(Number(args.offset)) || 0, 0);
      // An ID some row has: those rows, without reading every cell of the workbook.
      let ids = args.everywhere === true ? [] : recordsWithId(store, query, module);
      const byId = ids.length > 0;
      if (!byId)
        ids = db
          .prepare(
            `SELECT id FROM records WHERE missing = 0 AND observed = 1${module ? ' AND sheet = ?' : ''} AND (label LIKE ? OR values_json LIKE ?) ORDER BY updated_at DESC, row_num DESC`,
          )
          .all(...(module ? [module] : []), `%${query}%`, `%${query}%`)
          .map(r => r.id);
      // Within find_records' size budget (a Collection_data row with its lookups is a few kB).
      const records = [];
      let size = 0;
      for (const id of ids.slice(offset, offset + limit)) {
        const record = store.getRecord(id);
        const row = compact(record);
        size += json(row).length + 1;
        if (size > FIND_BUDGET && records.length) break;
        records.push(row);
        context.records.set(record.id, record);
        context.sources.set(record.id, recordSource(record));
      }
      const left = Math.max(ids.length - offset - records.length, 0);
      return withDateNote({
        records,
        total: ids.length,
        ...(byId ? { matched: `The rows whose own ID is ${query}. Rows that name it in another cell: everywhere: true.` } : {}),
        ...(left ? { truncated: true, next: `${left} more rows not shown: offset: ${offset + records.length}, or find_records with filters and fields.` } : {}),
      });
    }
    // The manifest's DATE_OF_COLLECTION / DATE_OF_PRESERVATION shown or asked for: with the note on which column holds the date.
    if (name === 'find_records') return withDateNote(await findRows(args, context), args);
    if (name === 'count_records') return withDateNote(countRecords(db, args), args);
    if (name === 'describe_sheet') return withDateNote(describeSheet(args));
    if (name === 'get_record') {
      // Its app recordId, or its ID in the sheet (W2B, a clutch number), in `sheet` when given.
      const named = resolveRows(store, [args.key !== undefined ? { sheet: args.sheet, key: args.key } : clip(args.id ?? args.recordId, 120)], {
        sheet: args.sheet ? clip(args.sheet, 100) : null,
      });
      if (named.problems.length) return { error: named.problems[0].error };
      const record = store.getRecord(named.ids[0]);
      if (!record) return { error: 'Record not found' };
      context.records.set(record.id, record);
      context.sources.set(record.id, recordSource(record));
      return withDateNote(compact(record, { allFormulas: args.formulas === true }));
    }
    if (['search_knowledge', 'read_document', 'list_documents', 'sync_documents'].includes(name))
      return runKnowledgeTool(knowledge, name, args, context);
    if (name === 'run_report') {
      const response = await reports.build({ kind: args.kind, module: args.module, field: args.field });
      if (response.status !== 200) return response.body;
      for (const item of response.body.sources) context.sources.set(item.id, { ...item, type: 'record' });
      // The chart's series repeats the rows: the model reads the rows.
      const result = { ...response.body, series: undefined, sources: response.body.sources.slice(0, 5) };
      context.results.push(result);
      const more = kept =>
        kept < result.rows.length ? { truncated: true, next: `${result.rows.length - kept} more rows not shown: count_records with filters and groupBy gives them in parts` } : {};
      return fitList(result, 'rows', RESULT_BUDGET - 500, more).out;
    }
    if (name === 'review_issues') {
      const show = String(args.show ?? 'issues');
      if (show === 'alerts') {
        const out = withoutMsgs(await freshAlerts(store));
        if (args.full === true || !out.preserveRule) return out;
        // The 30-preserved rule: how many species, those that reached it lately and those close to it; all of them with full.
        const { reached, ...rule } = out.preserveRule;
        const recent = reached.filter(s => s.recent || s.recentAfter);
        return {
          ...out,
          preserveRule: {
            ...rule,
            reached: reached.length,
            reachedLately: recent.map(({ species, preserved, reachedOn, after, recentAfter, lastPreserved }) => ({ species, preserved, reachedOn, after, recentAfter, lastPreserved })),
            rest: 'Every species that reached it, with its rows: full: true.',
          },
        };
      }
      if (show === 'agreed')
        return agreedFixes(store, { kind: args.kind ? clip(args.kind, 300) : undefined, limit: args.limit }, await freshIssues(store));
      if (show !== 'issues') return { error: 'show is issues (the default), agreed or alerts' };
      const found = await freshIssues(store);
      const out = checkData(
        store,
        {
          sheet: args.sheet ? clip(args.sheet, 100) : undefined,
          kind: args.kind ? clip(args.kind, 300) : undefined,
          recordId: args.recordId ? clip(args.recordId, 120) : undefined,
          limit: Math.min(Number(args.limit) || 20, 200),
          offset: args.offset,
        },
        found,
      );
      // The overview (no kind): the kinds explained, and the tab's other parts counted (the agreed
      // fixes waiting, the alerts). An answer about some kinds leaves those out.
      const overview = { kinds: undefined };
      if (!args.kind) {
        const agreed = agreedFixes(store, {}, found);
        overview.kinds = out.kinds;
        overview.agreed = { fixes: agreed.total, tasks: agreed.tasks.length, needsValue: agreed.needsValue.length, stale: agreed.stale.length };
        overview.alerts = (await freshAlerts(store)).alerts.length;
      }
      const { rows: issues, ...table } = tableOf(
        withoutMsgs(out.issues).map(({ id, ...i }) => (out.issues.length >= TABLE_FROM && id === `${i.kind}:${i.recordId}:${i.field}` ? i : { id, ...i })),
        { keep: ['recordId'] },
      );
      const page = { ...out, ...overview, ...table, issues };
      const more = kept =>
        kept < out.issues.length || out.offset + out.issues.length < out.total
          ? { truncated: true, next: `Issues from ${out.offset + kept} on not shown${kept < out.issues.length ? ' (size limit)' : ''}: review_issues with offset: ${out.offset + kept}, or one kind or sheet` }
          : {};
      const fitted = fitList({ ...page, ...more(page.issues.length) }, 'issues', RESULT_BUDGET - 500, more);
      for (const issue of out.issues.slice(0, fitted.kept).filter(i => i.recordId))
        context.sources.set(issue.recordId, { id: issue.recordId, type: 'record', sheet: issue.sheet, row: issue.row, label: issue.label });
      return fitted.out;
    }
    if (name === 'find_walk') {
      if (args.refresh) {
        if (!EDITORS.includes(context.user.role)) return { error: 'Your role cannot refresh Wikiloc profiles' };
        return await refreshAndFindWalk(store, args, context.user, {
          walkWaitMs: config.walkWaitMs ?? WALK_WAIT_MS,
          walkPollMs: config.walkPollMs ?? WALK_POLL_MS,
        });
      }
      return findWalk(store, args);
    }
    if (name === 'queue_walk') {
      if (!EDITORS.includes(context.user.role)) return { error: 'Your role cannot queue walks' };
      return queueWalk(store, { url: clip(args.url, 500), refresh: !!args.refresh }, context.user);
    }
    if (name === 'get_walk') return await getWalk(args);
    if (name === 'propose_changes') {
      const missing = args.missingFormulas ? await missingFormulaChanges(args) : null;
      if (missing?.error) return missing;
      const out = proposeChanges(missing ? missing.args : args, context, { known: await latestIssues(store) });
      return withGoogle(missing?.left && !out.error ? { ...out, missingFormulasLeft: missing.left } : out);
    }
    if (name === 'update_proposal') return updateProposal(args, context, await latestIssues(store));
    if (name === 'get_proposal') return getProposal(args, context);
    if (name === 'list_proposals') return listProposals(args, context);
    if (name === 'show_rows') return showRows(args, context);
    if (name === 'review_suggestions') {
      const out = await suggestionPage(store, {
        source: args.source ? clip(args.source, 300) : undefined,
        certainty: args.certainty ? clip(args.certainty, 100) : undefined,
        sheet: args.sheet ? clip(args.sheet, 100) : undefined,
        recordId: args.recordId ? clip(args.recordId, 120) : undefined,
        q: args.q ? clip(args.q, 100) : undefined,
        limit: Math.min(Number(args.limit) || 20, 200),
        offset: args.offset,
      });
      for (const s of out.items)
        context.sources.set(s.recordId, { id: s.recordId, type: 'record', sheet: s.sheet, row: s.row, label: s.label });
      const { rows: items, ...table } = tableOf(withoutMsgs(out.items), { keep: ['recordId'] });
      // What the sources and groups are, on the first page only.
      const { sources, groups, ...page } = withoutMsgs({ ...out, items: [] });
      const about = out.offset ? {} : { sources, groups, certainties: CERTAINTIES };
      const left = out.total - out.offset - items.length;
      return { ...page, ...about, ...table, items, ...(left > 0 ? { next: `${left} more: offset: ${out.offset + items.length}` } : {}) };
    }
    if (name === 'match_notebook') return withGoogle(await matchNotebook(args, context));
    if (HISTORY_TOOL_NAMES.has(name)) return runHistoryTool(store, name, args, context, { publicUrl: config.publicUrl });
    if (INVITE_TOOL_NAMES.has(name)) {
      if (inWorker) return { error: 'Call it again in a moment.' };
      // The person's role at this moment (agentTurn reads it at the call's start; read again here too).
      const row = db.prepare('SELECT role, active FROM users WHERE id = ?').get(context.user.id);
      return runInviteTool(invites(), name, args, { ...context.user, role: row?.active ? row.role : null });
    }
    if (name === 'sync_photo_links') return photoLinks ? photoLinks.run(args, context.user, context) : { error: 'Call it again in a moment.' };
    if (name === 'organize_photos') return photoLinks ? photoLinks.organize(args, context.user, context) : { error: 'Call it again in a moment.' };
    if (name === 'drive_space') return photoLinks ? photoLinks.driveSpace(context.user) : { error: 'Call it again in a moment.' };
    // The instructions' comments and changes live in the app's thread (server/doc-review.mjs).
    if (DOC_TOOL_NAMES.has(name)) return docReview && !inWorker ? docReview.runTool(name, args, { user: context.user, external: !!context.external, chat: context.t3 && !context.external ? (chatOfCall(context)?.id ?? null) : null }) : { error: 'Call it again in a moment.' };
    if (MEETING_DOC_TOOL_NAMES.has(name)) return meetingDocs ? meetingDocs.run(name, args, context.user) : { error: 'Call it again in a moment.' };
    if (RENAME_TOOL_NAMES.has(name)) return renamePhotos ? renamePhotos.run(name, args, context.user) : { error: 'Call it again in a moment.' };
    // A rack read goes at once into this chat's deposit (its proposal): the grid, the fields, the tube-locations rows.
    if (name === 'rack_read_photos') {
      const out = await rackTools.run(name, args, context.user);
      if (out.error || !out.wells || !EDITORS.includes(context.user.role)) return out;
      const confirmed = !!(args.rack_code_beside || args.a1_tube || args.corner_tube) && !out.orientation.assumed;
      const saved = saveDeposit(context, depositOf(context), d => {
        const entry = { reading: out.reading, photos: out.photos.map(p => p.photo).filter(Boolean), ...(confirmed ? { confirmed: true } : {}) };
        const at = out.rack_id ? d.racks.findIndex(r => r.rack_id === out.rack_id) : -1;
        // The corner the person said before stands: a FluidX code read again would place it without asking.
        const said = d.racks[at]?.confirmed === true ? d.racks[at].code_beside : null;
        const read = out.orientation.rack_code_beside;
        if (!confirmed && said && read && [read, turnedWell(read)].includes(said)) Object.assign(entry, { code_beside: said, confirmed: true });
        // The same rack read again: its fields kept, and the wells the person set in its rows (set, moves); the rest read anew.
        if (at >= 0) d.racks[at] = { ...Object.fromEntries([...RACK_FIELDS, 'set', 'moves'].filter(f => d.racks[at][f] !== undefined).map(f => [f, d.racks[at][f]])), ...entry };
        else if (d.racks.length >= 20) return { error: 'A deposit holds at most 20 racks: apply this one first.' };
        else d.racks.push(entry);
        return null;
      });
      return { ...out, deposit: depositAnswer(saved, context) };
    }
    if (SCAN_TOOL_NAMES.has(name)) {
      if (name === 'scan_get') return scanGet(store, args);
      const saved = createDepositFromScan(context, args);
      const issues = saved.issues?.map(i => i.message) ?? [];
      return { ...(saved.error ? { error: saved.error } : depositAnswer(saved, context)), ...(issues.length ? { issues } : {}) };
    }
    if (name === 'rack_deposit') {
      if (!EDITORS.includes(context.user.role)) return { error: 'Your role cannot propose edits' };
      const found = depositOf(context, args.proposal ?? null);
      if (!found) return { error: 'No rack deposit in this chat yet: read a rack first (rack_read_photos).' };
      return depositAnswer(saveDeposit(context, found, (d, wellsOf, shown) => editDeposit(d, args, wellsOf, shown)), context);
    }
    if (name === 'rack_report' && !Array.isArray(args.racks)) {
      const found = depositOf(context, args.proposal ?? null);
      if (!found) return { error: 'No rack deposit in this chat yet: read a rack first (rack_read_photos).' };
      // The deposit sheet (Anexo1), and the tube-locations changes to paste by hand (each made when it can be).
      const files = await depositFiles(found, context.user, { drive: !!args.drive });
      const changes = depositChanges(anyProposal(found.id), context.user);
      // The deposit sheet refused (a field missing) beside changes that could be made: said apart, not as the answer's error.
      const sheetPart = files.error && !changes.error ? { deposit_sheet_error: files.error, deposit_sheet_problems: files.problems ?? [] } : files;
      return {
        ...sheetPart,
        ...(changes.error
          ? { changes_not_ready: changes.problems?.length ? changes.problems : [changes.error] }
          : { changes_download: changes.markdown, changes_rows: changes.rows }),
      };
    }
    if (RACK_TOOL_NAMES.has(name)) return rackTools.run(name, args, context.user);
    if (SITE_TOOL_NAMES.has(name)) return siteUpdates ? siteUpdates.run(args, context.user) : { error: 'Call it again in a moment.' };
    if (DRIVE_PHOTO_TOOL_NAMES.has(name)) return drivePhotos ? drivePhotos.run(name, args, context.user, context) : { error: 'Call it again in a moment.' };
    if (GALLERY_TOOL_NAMES.has(name)) return gallery.run(args, context.user, context);
    if (MAPS_TOOL_NAMES.has(name)) return fitResult(await mapsTools.run(name, args), { narrow: 'ask for a smaller limit or a narrower region' });
    if (WEATHER_TOOL_NAMES.has(name)) return weather.run(name, args);
    if (WA_SEARCH_TOOL_NAMES.has(name)) return fitResult(waSearch.run(args, context.user), { narrow: 'ask for fewer messages (a smaller limit, more words, dates) or page with offset' });
    if (PHOTO_FACTS_TOOL_NAMES.has(name)) return fitResult(runPhotoFactsTool(store, args, context), { narrow: 'ask for fewer CAMs, or page with offset' });
    if (CURATION_TOOL_NAMES.has(name)) {
      if (!EDITORS.includes(context.user.role)) return { error: 'Your role cannot change the database' };
      return curation.run(args, context.user, context);
    }
    if (name === 'apply_proposal') {
      const proposal = db
        .prepare('SELECT * FROM ai_proposals WHERE id = ? AND thread_id = ?')
        .get(String(args.proposalId ?? ''), context.threadId);
      if (!proposal) return { error: 'Proposal not found in this conversation' };
      if (isTable(proposal)) return { error: NOT_A_PROPOSAL };
      // A reading of the photo folders: written as sync_photo_links writes it. A plan of changes to the files: made from its card.
      if (isSync(proposal)) {
        if (parse(proposal.sync_json)?.type === 'curation') return { error: 'The person ticks the fixes and presses «Aplicar» on that card.' };
        if (!photoLinks) return { error: 'Call it again in a moment.' };
        return parse(proposal.sync_json)?.type === 'files'
          ? photoLinks.organize({ plan: proposal.id }, context.user, context)
          : photoLinks.run({ confirmed: true, scan: proposal.id }, context.user, context);
      }
      // Applied already (in the app, by the person, or earlier in this chat): what became of it, as an answer, not a
      // failed call ("Sí, aplica" after it was applied: production, 4 Nov eval critic round). Nothing is written.
      if (proposal.status === 'applied') return { ...closedAnswer(proposal), alreadyApplied: true };
      try {
        const out = await applyProposal(proposal, context.user, {
          requestId: `ai-${randomUUID()}`,
          indexes: args.indexes,
          sheets: typeof args.sheet === 'string' && args.sheet.trim() ? [args.sheet.trim()] : null,
          reason: tpl('Confirmado en el chat'),
          doubtful: args.confirmDoubtful === true ? 'confirm' : args.skipDoubtful === true ? 'skip' : null,
        });
        context.applied.push(proposal.id);
        return withGoogle({
          status: out.status,
          ...(out.status === 'queued'
            ? {
                queued:
                  'Applied and kept in the app: Google Sheets is slow or not answering now (the workbook recalculates for minutes after edits), so these changes are written automatically, in order, as soon as Google answers. Cambios propuestos shows the proposal as «waiting for Google Sheets» until then. Tell the person; nothing more is needed from them or from you.',
                workbook: out.workbook,
              }
            : {}),
          rows: out.applied.length,
          ...(out.left ? { stillPending: out.left } : {}),
          ...(out.keptFromSheet ? { keptFromSheet: sheetList(out.keptFromSheet) } : {}),
          ...(out.doubtful ? { doubtful: out.doubtful } : {}),
          ...(out.unreadable
            ? {
                unreadable: unreadableList(out.unreadable),
                unreadableNote:
                  'These cells could not be read and nobody filled them: they were left as the sheet has them (empty). Ask the person for their values; they go in a new proposal.',
              }
            : {}),
        });
      } catch (e) {
        if (e.code === 'proposal_changed')
          return { error: 'Not applied: the proposal was revised while it was being checked. get_proposal, then apply again.' };
        if (e.code === 'sheet_changed_again')
          return {
            error: 'Not applied: cells edited in the sheet again after the person chose',
            cells: sheetList(e.details.again),
            todo: 'The person chooses again in the table (the sheet\'s value or yours), or you re-check them and update_proposal.',
          };
        // Sent, but Google did not confirm it in time: the app reads those cells again and settles the save itself.
        if (e.code === 'WRITE_UNCERTAIN')
          return withGoogle({
            status: 'unconfirmed',
            unconfirmed:
              'Sent to Google Sheets, which did not confirm it in time (the workbook is probably recalculating). The app reads those cells again on its own and Historial shows the save once settled; the proposal shows needs_review meanwhile. Tell the person; once Google answers, compare its cells with the sheet (find_records) before applying it again.',
          });
        if (e.code === 'nothing_selected' && e.details?.unreadable)
          return {
            error: 'Not applied: nothing to write yet, only unreadable cells still empty',
            unreadable: unreadableList(e.details.unreadable),
            todo: 'Ask the person for the values of these cells (they type them in the table, or tell you: update_proposal), then apply again.',
          };
        // Nothing was written: the person has to look at the doubtful cells first.
        if (e.code === 'doubtful_unchecked') {
          const changes = parse(proposal.changes_json) ?? [];
          return {
            error: 'Not applied: doubtful cells not checked yet',
            doubtful: e.details.doubtful.slice(0, 60).map(d => ({
              index: d.index,
              label: d.label,
              field: d.field,
              value: readable(d.sheet, d.field, d.value),
              alternatives: d.alternatives.map(a => readable(d.sheet, d.field, a)),
              ...(d.reason ? { reason: d.reason } : {}),
            })),
            count: e.details.doubtful.length,
            rows: changes.length,
            ...(e.details.unreadable?.length
              ? {
                  unreadable: unreadableList(e.details.unreadable),
                  unreadableNote: 'Cells nobody could read, still empty: ask the person for them too; applying leaves them as the sheet has them.',
                }
              : {}),
            todo: 'Ask the person about these cells (value, alternatives, why). They check them in the table (edit, pick an alternative, or «Marcar revisadas»), or tell you: then update_proposal (the value they say, or rows[].checked for the ones they confirm) and apply again. Only when they explicitly say to apply them as they are: apply_proposal with confirmDoubtful; to write only the sure cells: skipDoubtful.',
          };
        }
        // Google's own reason for a rejected save (a protected range, a bad request) helps fix it.
        const status = db.prepare('SELECT status FROM ai_proposals WHERE id = ?').get(proposal.id)?.status;
        return {
          error: clip(e.message, 300),
          details: e.details?.items?.slice(0, 10),
          ...(e.details?.protected ? { protectedCells: e.details.protected.slice(0, 10) } : {}),
          ...(e.details?.cause ? { cause: clip(e.details.cause, 300) } : {}),
          proposalStatus: status,
          ...(status === 'pending' && e.code !== 'proposal_used'
            ? { note: 'Nothing was written; the proposal is still pending, with this reason in get_proposal (lastError): correct it with update_proposal and apply it again.' }
            : {}),
        };
      }
    }
    return { error: 'Unknown tool' };
  }

  function initialsFor(user) {
    const name = String(user.displayName || user.username || '').trim();
    const words = name.toLowerCase().split(/\s+/).filter(Boolean);
    let known = [];
    try {
      known = [...new Set(cachedRows(store, 'Collection_data').map(r => String(r.values.Collector ?? '')))].filter(c => c.includes(' - '));
    } catch {
      /* No mirrored rows (tests). */
    }
    const match = known.find(c => words.length && words.every(w => c.toLowerCase().includes(w)));
    const letters = words.map(w => w.replace(/[^\p{L}]/gu, '')[0]).filter(Boolean);
    return match ? match.split(' - ')[0].trim() : letters.join('').toUpperCase() || 'APP';
  }

  /**
   * An agent outside the app (T3 Code) using a personal token: it acts as that
   * person, and its proposals go to their "T3 Code" conversation for review.
   */
  const agents = new Map();
  /** A person's conversation with a fixed title (T3 Code, Revisión de datos), created on first use. */
  function namedThread(user, title) {
    const find = () => db.prepare('SELECT id FROM ai_threads WHERE owner_id = ? AND title = ? ORDER BY rowid LIMIT 1').get(owner(user), title);
    const found = find();
    if (found) return found.id;
    // One statement: the app and the assistant's worker asking at once still make one conversation.
    db.prepare(
      'INSERT INTO ai_threads (id,owner_id,title,created_at,updated_at) SELECT ?,?,?,?,? WHERE NOT EXISTS (SELECT 1 FROM ai_threads WHERE owner_id = ? AND title = ?)',
    ).run(randomUUID(), owner(user), title, now(), now(), owner(user), title);
    return find().id;
  }
  function agentTurn(token) {
    const hash = createHash('sha256').update(token).digest('hex');
    const row = db
      .prepare(
        'SELECT u.*, t.label AS token_label FROM ai_tokens t JOIN users u ON u.id = t.user_id WHERE t.token_hash = ? AND t.revoked_at IS NULL AND u.active = 1',
      )
      .get(hash);
    if (!row) return null;
    const user = { id: row.id, username: row.username, displayName: row.display_name, role: row.role };
    // A token labelled «external»: a proposer outside T3 (tools/lab/doc-proposals.md); its doc changes have no chat.
    const external = row.token_label === 'external';
    const thread = { id: namedThread(user, 'T3 Code') };
    const cached = agents.get(hash);
    // The person as they are now (role, name), not as at the chat's first call: someone lowered to observer
    // mid-chat cannot apply from it. Each call copies the context, so it acts with this user.
    if (cached?.context.threadId === thread.id) {
      cached.context.user = user;
      return cached;
    }
    const turn = {
      context: {
        threadId: thread.id,
        user,
        records: new Map(),
        sources: new Map(),
        results: [],
        proposals: [],
        applied: [],
        external,
      },
    };
    agents.set(hash, turn);
    return turn;
  }

  /** MCP (streamable HTTP, JSON replies) for T3 Code's chats, with the person's token (scripts/t3-provision.mjs). */
  async function mcp(headers, body) {
    const token = /^Bearer\s+(\S+)$/.exec(String(headers.authorization ?? ''))?.[1];
    const turn = token && agentTurn(token);
    const id = body?.id ?? null;
    if (!turn)
      return { status: 401, body: { jsonrpc: '2.0', id, error: { code: -32001, message: 'Unauthorized' } } };
    const result = value => ({ status: 200, body: { jsonrpc: '2.0', id, result: value } });
    const method = String(body?.method ?? '');
    if (method.startsWith('notifications/')) return { status: 202, body: null };
    if (method === 'initialize') return result(mcpInitialize(body.params?.protocolVersion));
    if (method === 'ping') return result({});
    if (method === 'tools/list') return result({ tools: mcpTools() });
    if (method === 'tools/call') {
      let out;
      // A T3 Code chat's call: its own list of proposals (chats call at the same time), and Claude's
      // tool-use id, which T3 records with the call: the proposals it drafts are shown with that chat.
      const context = { ...turn.context, proposals: [], t3: { toolUseId: clip(body.params?._meta?.['claudecode/toolUseId'], 100) || null } };
      const before = context.proposals.length;
      try {
        out = await executeTool(String(body.params?.name ?? ''), body.params?.arguments ?? {}, context);
      } catch (e) {
        out = { error: clip(e.message, 300) };
      }
      // Proposals from T3 Code are shown in the app for review (Asistente → Cambios propuestos).
      if (context.proposals.length > before) {
        const fresh = context.proposals.splice(before);
        insertMessage(turn.context.threadId, 'assistant', 'Propuesta desde T3 Code', [], [], fresh);
        out = {
          ...out,
          review: 'The person reviews it in the app: Asistente → Cambios propuestos, or tells you to apply it.',
        };
      }
      // Within one answer's size (server/tool-budget.mjs): the tools cut their own lists where they
      // can say how to go on; anything still too long loses the end of its longest lists, and says so.
      // Pictures a tool answers with (rename_photos_look) go beside its text.
      const pictures = out?.[IMAGES] ?? [];
      out = fitResult(out, {
        narrow: HISTORY_TOOL_NAMES.has(String(body.params?.name ?? ''))
          ? 'narrow it with recordId, field(s), text or dates, or a smaller maxChanges or limit'
          : 'ask for less (filters, fewer columns, a smaller limit) or page with offset',
      });
      // `query` answers in text lines (its rows), the other tools in JSON.
      return result({
        content: [{ type: 'text', text: typeof out === 'string' ? out : json(out) }, ...pictures.map(p => ({ type: 'image', data: p.data, mimeType: p.mimeType }))],
        isError: Boolean(out?.error),
      });
    }
    return { status: 200, body: { jsonrpc: '2.0', id, error: { code: -32601, message: 'Method not found' } } };
  }

  const notebooks = createNotebookMatcher({ store, db, newIds: idsFor, draftChanges, initialsFor });

  /**
   * A transcribed notebook page matched with its sheet (match_notebook): one
   * proposal for the page, replacing the page's earlier one when Claude matches
   * it again after a correction.
   */
  async function matchNotebook(given, context) {
    // A notebook-reader's file (linesFile) in the person's own workspace, else in the calling chat's: its lines are read here.
    let loaded = withLinesFile(given, { workspaces, username: context.user?.username });
    if (loaded.error) {
      const chatRoot = await chatRootOf(context);
      if (chatRoot) loaded = withLinesFile(given, { workspaces, username: context.user?.username, chatRoot });
    }
    if (loaded.error) return { error: loaded.error };
    const args = loaded.args;
    if (!Array.isArray(args.lines) && typeof args.lines !== 'string') return { error: 'Give `lines` or `linesFile`. Nothing was proposed.' };
    let matched;
    try {
      matched = notebooks.match(args, context.user);
    } catch (e) {
      return { error: clip(e.message, 300) };
    }
    const editor = EDITORS.includes(context.user.role);
    const replaced = args.replaceProposalId
      ? db
          .prepare("SELECT * FROM ai_proposals WHERE id = ? AND owner_id = ? AND status = 'pending'")
          .get(String(args.replaceProposalId), owner(context.user))
      : null;
    // A page applied one sheet at a time: its written rows stay as they were written.
    if (replaced && (parse(replaced.changes_json) ?? []).some(c => c.applied))
      return {
        error: `Proposal ${replaced.id} has rows written already (its ${[...new Set((parse(replaced.changes_json) ?? []).filter(c => c.applied).map(c => c.sheet))].join(', ')} rows): match the page without replaceProposalId, or correct the rest with update_proposal.`,
      };
    const { review } = matched;
    // The same rows in another pending proposal: the page matched again, maybe in another conversation.
    // Context rows (includeUnchanged) write nothing: they neither overlap nor make a proposal alone.
    const writes = matched.changes.some(c => !c.context);
    // Each with how much of it the sheet has; one a later applied copy of the page wrote is closed.
    const overlaps = writes ? overlapsWith(matched.changes, [replaced?.id]).map(o => overlapState(o, context.user)) : [];
    const reason = `Cuaderno ${KINDS[review.kind].label} (${review.sheet})${args.title ? `: ${clip(args.title, 120)}` : ''}`;
    const sheets = [...new Set([review.sheet, ...matched.changes.map(c => c.sheet)])];
    const viewLeftOut = [];
    const view = readView(args.view, sheets, replaced ? parse(replaced.view_json ?? 'null') : null, viewLeftOut);
    if (view?.error) return { error: `${view.error}. Nothing was proposed.` };
    let proposal = null;
    let conflicts = [];
    let replacedAiEdits = [];
    if (editor && replaced && writes) {
      // The corrected page takes the place of its proposal (same id): the table beside the chat changes in place.
      const carried = carryPersonEdits(parse(replaced.changes_json) ?? [], matched.changes, context.user);
      conflicts = carried.conflicts;
      replacedAiEdits = carried.replacedAiEdits;
      // A page an older chat left pending, read again in a new one, moves to the chat that read it again
      // (several chats' pages gathered for one review).
      const here = context.t3 ? chatOfCall(context) : null;
      if (here && here.id !== replaced.t3_thread) {
        db.prepare('UPDATE ai_proposals SET t3_thread = ?, t3_title = ? WHERE id = ?').run(here.id, here.title, replaced.id);
        replaced.t3_thread = here.id;
      } else if (!here && context.t3?.toolUseId) moveWhenKnown(replaced.id, context.t3.toolUseId, owner(context.user));
      const saved = saveRevision(replaced, carried.changes, 'ai', reason, null, { view_json: view ? json(view) : null });
      if (saved === false)
        return {
          error: `Nothing was proposed: the person edited this page's table meanwhile. Call match_notebook again with the same replaceProposalId (their edits are kept).`,
        };
      if (saved !== null) proposal = { id: replaced.id, chat: chatOf(replaced, context) };
    } else if (editor && replaced) {
      db.prepare("UPDATE ai_proposals SET status = 'discarded' WHERE id = ? AND status = 'pending'").run(replaced.id);
      changed(owner(context.user));
    }
    if (editor && writes && !proposal) proposal = saveProposal(matched.changes, reason, context, [], view);
    // The page and its photos (T3 attachments, this chat's or an older one's), kept with the proposal: its table follows
    // the whole page, beside the photo. A page matched again without photos keeps the ones it had.
    let refused = [];
    if (proposal) {
      const stored = db.prepare('SELECT t3_thread, page_json FROM ai_proposals WHERE id = ?').get(proposal.id);
      const kept = parse(stored?.page_json ?? 'null')?.photos ?? [];
      const given = photosOf(config.t3?.home, args, kept);
      refused = given.refused;
      const photos = args.photo ? given.photos : kept;
      db.prepare('UPDATE ai_proposals SET page_json = ? WHERE id = ?').run(json({ ...matched.page, photos }), proposal.id);
    }
    const stored = proposal ? db.prepare('SELECT * FROM ai_proposals WHERE id = ?').get(proposal.id) : null;
    const order = stored ? orderDiffers(stored) : {};
    const known = await latestIssues(store);
    return {
      ...matchSummary(matched, proposal?.id),
      ...(() => {
        const { lookAt: look } = lookAtRows(stored ? (parse(stored.changes_json) ?? []) : matched.changes, known);
        return look ? { lookAt: briefLookAt(look) } : {};
      })(),
      ...(proposal ? proposalLink(proposal.id, proposal.chat) : {}),
      ...(refused.length
        ? {
            photoNotShown: refused,
            photoNote: PHOTO_NOTE,
          }
        : {}),
      ...(replaced ? { replaced: replaced.id } : {}),
      ...(conflicts.length
        ? {
            conflicts,
            conflictNote: 'Cells the person corrected by hand in the table were kept. Tell the person where your new reading differs.',
          }
        : {}),
      // Your earlier update_proposal edits are kept, except where the new reading differs: these.
      ...(replacedAiEdits.length ? { replacedAiEdits } : {}),
      ...(overlaps.length ? { overlaps } : {}),
      ...order,
      ...(viewLeftOut.length ? { viewLeftOut, viewLeftOutNote: VIEW_LEFT_OUT_NOTE } : {}),
      ...(!editor ? { note: 'This person can only read the workbook: nothing was proposed' } : {}),
    };
  }

  /** The photo archive's work that reads every envelope: the summary, and a new card. */
  const curationHere = {
    summary: query => curationSummary(store, query),
    show: (args, context) => curation.run(args, context.user, context),
  };
  /** Who does it for the app's requests (server/assistant-host.mjs: a tools worker), or null: here. */
  let curationAway = null;
  async function curationWork(what, ...args) {
    if (curationAway)
      try {
        return await curationAway[what](...args);
      } catch (e) {
        // A worker left aside: the work here, as before. Too long, or it stopped halfway: said, not done twice.
        if (e.code !== 'DEGRADED') throw e;
      }
    return curationHere[what](...args);
  }

  let photoCopies = null;
  /**
   * GET /api/proposals/:id/photos/:n?size=thumb|view: a photo of a notebook
   * page's proposal (or of a table read from photos), upright (`raw` bytes for index.mjs). For its owner and for
   * anyone who may edit proposals (a chat handed over), and only a file in the
   * T3 attachments folder.
   */
  async function proposalPhoto(id, n, user, query, headers = {}) {
    // Its owner, or anyone on the team who may edit proposals (a chat handed over to finish).
    const find = () => teamProposal(id, user);
    let proposal = find();
    // A proposal whose chat is not linked yet (T3 records the call a moment later).
    if (proposal && !proposal.t3_thread) {
      linkByToolUse(proposal.owner_id);
      proposal = find();
    }
    const photo = proposal ? parse(proposal.page_json ?? 'null')?.photos?.[n] : null;
    const file = photo ? attachmentFile(config.t3?.home, photo.file) : null;
    if (!file) return bad(404, 'not_found', 'Photo not found.');
    photoCopies ??= createPhotoCopies({
      dir: (() => {
        const base = config.photoCacheDir || photoCacheDir({}, db.location?.() ?? null);
        return base ? `${base}/proposals` : null;
      })(),
    });
    const copy = await photoCopies.get(file.path, photo.rotate ?? 0, PHOTO_SIZES[query.size] ?? PHOTO_SIZES.thumb);
    const cache = { etag: copy.etag, 'cache-control': 'private, max-age=86400' };
    if (headers['if-none-match'] === copy.etag) return { status: 304, raw: null, headers: cache };
    return {
      status: 200,
      raw: copy.data,
      headers: { ...cache, 'content-type': copy.mime, 'x-content-type-options': 'nosniff', 'content-security-policy': 'sandbox; default-src none' },
    };
  }

  async function handle({ method, path, body = {}, user, query = {}, page = null, headers = {} }) {
    // The «Fotos» tab's own requests (server/rename-photos.mjs).
    if (path.startsWith('/api/rename/')) return (await renamePhotos?.handle({ method, path, body, query, user })) ?? null;
    if (!/^\/api\/(chat|reports|knowledge|ai|proposals|photo-links|photo-curation|sites|drive-photos)(?:\/|$)/.test(path)) return null;
    if (!user || !owner(user)) return bad(401, 'unauthorized', 'Sign in to use the assistant.');
    const photoMatch = /^\/api\/proposals\/([0-9a-f-]{36})\/photos\/(\d{1,2})$/.exec(path);
    if (photoMatch && method === 'GET') return proposalPhoto(photoMatch[1], Number(photoMatch[2]), user, query, headers);
    if (path === '/api/reports') return reports.handle({ method, path, query, user });

    if (path === '/api/knowledge' && method === 'GET') {
      const passages = await knowledge.search({ query: query.q, kind: query.kind, from: query.from, to: query.to, perDoc: 1 });
      return { status: 200, body: { documents: passages } };
    }
    const docMatch = /^\/api\/knowledge\/([A-Za-z0-9_-]{20,80})$/.exec(path);
    if (docMatch && method === 'GET') {
      const doc = await knowledge.get(docMatch[1]);
      return doc
        ? {
            status: 200,
            body: { id: doc.id, title: doc.title, kind: doc.kind, date: doc.date, text: doc.text, sourceUrl: doc.sourceUrl },
          }
        : bad(404, 'not_found', 'Document not found.');
    }
    if (path === '/api/chat/proposals' && method === 'GET') {
      const me = owner(user);
      // chat: 'all' (default), 'app' (made outside T3 chats), a T3 thread id, or 'auto': the chat
      // T3 shows (see followed()); follow = that chat as the page last got it. seen = the chat the
      // page's T3 frame shows (server/t3bridge.mjs): a thread id, 'draft' or 'none'.
      const asked = String(query.chat ?? 'all');
      const follow = String(query.follow ?? '') || null;
      const seen = /^(?:[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}|draft|none)$/.test(String(query.seen ?? ''))
        ? String(query.seen)
        : null;
      // wait=1 with the revision the page holds: answer when a proposal is added, applied or
      // discarded (or after 20 s), so the Asistente tab shows edits as the assistant drafts them;
      // with T3, also when another chat is opened there (a page whose frame says so asks again itself).
      const held = String(query.revision ?? '');
      // Another person's chat on screen (or asked for), or another person's proposal: its proposals, live.
      const UUID_RE = /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/;
      const thread = query.only ? null : asked === 'auto' ? (UUID_RE.test(seen ?? '') ? seen : null) : UUID_RE.test(asked) ? asked : null;
      const team = EDITORS.includes(user.role);
      const of = !team ? me : query.only ? (anyProposal(query.only)?.owner_id ?? me) : thread ? (ownerOfChat(thread) ?? me) : me;
      if (query.wait)
        await waitForChange(
          of,
          held,
          config.proposalWaitMs ?? 20000,
          t3 && !query.only && !seen ? () => followed(user, chatGroups(me)).chat !== follow : null,
          page,
        );
      linkByToolUse(of);
      void linkByResult(of).catch(e => console.error('Proposals by chat:', e.message));
      const revision = revisionOf(of);
      const groups = chatGroups(me);
      const followNow = followed(user, groups, seen);
      const scope = query.only ? { chat: 'all', how: 'only' } : asked === 'auto' ? followNow : { chat: asked, how: 'chosen' };
      // One chat (or one proposal): whoever's it is; otherwise the person's own.
      const anyone = team && (!!query.only || (scope.chat !== 'all' && scope.chat !== 'app' && scope.chat !== 'draft'));
      const select = `SELECT p.*, t.title FROM ai_proposals p JOIN ai_threads t ON t.id = p.thread_id WHERE ${anyone ? '1 = 1' : 'p.owner_id = ?'}`;
      // A new chat in T3 (a draft): no proposals yet.
      const where = query.only
        ? ' AND p.id = ?'
        : scope.chat === 'all'
          ? ''
          : scope.chat === 'app'
            ? " AND coalesce(p.t3_thread, '') = ''"
            : scope.chat === 'draft'
              ? ' AND 0'
              : ' AND p.t3_thread = ?';
      const args = [...(anyone ? [] : [me]), ...(query.only ? [String(query.only)] : ['all', 'app', 'draft'].includes(scope.chat) ? [] : [scope.chat])];
      const order = 'ORDER BY p.created_at DESC, p.rowid DESC';
      // all=1: the pending ones and the last few reviewed, latest applied or discarded first (the panel shows five),
      // not every old proposal on each change.
      // Tables shown (show_rows) go with the pending ones; a closed one only on its own page.
      const rows = [
        ...db.prepare(`${select}${where} AND p.status IN ('pending', 'partial', 'applying', 'queued', 'shown') ${order} LIMIT 200`).all(...args),
        ...(query.all
          ? db
              .prepare(
                `${select}${where} AND p.status NOT IN ('pending', 'partial', 'applying', 'queued', 'shown'${query.only ? '' : ", 'closed'"}) ORDER BY coalesce(p.applied_at, p.updated_at, p.created_at) DESC, p.rowid DESC LIMIT ?`,
              )
              .all(...args, Math.min(Number(query.reviewed) || 5, 50))
          : []),
      ];
      // Titles as T3 shows them now (T3 names a chat after its first message, and it can be renamed).
      const threadIds = [...groups.keys(), scope.chat, followNow.chat, ...rows.map(r => r.t3_thread)];
      const named = id => id && id !== 'app' && id !== 'all' && id !== 'draft';
      const titles = t3 ? t3.threads(threadIds.filter(named)) : new Map();
      const titleOf = id => (named(id) ? (titles.get(id)?.title ?? groups.get(id)?.title ?? null) : null);
      const chats = [...groups.values()]
        .sort((a, b) => (a.at < b.at ? 1 : -1))
        .map(g => ({ id: g.id, title: titleOf(g.id), pending: g.pending }));
      const head = {
        scope: { ...scope, title: titleOf(scope.chat) },
        follow: { ...followNow, title: titleOf(followNow.chat) },
        chats,
      };
      // stamp: the chats and titles the page shows besides the proposals. Still the page's, and no
      // change but its own edits: it keeps its list (a long poll that ran out says only that).
      const stamp = createHash('sha1')
        .update(json([head, rows.map(r => [r.t3_thread, titles.get(r.t3_thread)?.title ?? null])]))
        .digest('base64url')
        .slice(0, 12);
      if (query.wait && held && caughtUp(of, held, page) && query.stamp === stamp)
        return { status: 200, body: { unchanged: true, revision, stamp } };
      // The proposals the page holds as they are now (their digests, `have`) are not sent again: a long
      // proposal (hundreds of rows) goes once, then only when it changes.
      const have = new Set(String(query.have ?? '').split(',').slice(0, 400).filter(d => d.length === 12));
      // lean=1: whole only the first cards and those whose rows the page has (`rows`: their ids); one proposal alone, always.
      const full = query.lean && !query.only ? new Set(String(query.rows ?? '').split(',').filter(id => UUID_RE.test(id)).slice(0, 200)) : null;
      const proposals = await listedList(rows, titles, have, full);
      // The first request of a page (no revision held): tagged, so a reload with nothing new is a 304.
      return { status: 200, tagged: !held, body: { revision, stamp, ...head, proposals } };
    }
    // A cell edited by the person in the table (Asistente → Cambios propuestos), checked as a save checks it.
    const editMatch = /^\/api\/chat\/proposals\/([0-9a-f-]{36})\/edit$/.exec(path);
    if (editMatch && method === 'POST') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot edit proposals.');
      let proposal = teamProposal(editMatch[1], user);
      if (!proposal) return bad(404, 'not_found', 'Proposal not found.');
      if (isTable(proposal) || isSync(proposal)) return bad(409, 'read_only_table', 'Una tabla del asistente solo se lee.');
      if (proposal.status !== 'pending') return bad(409, 'proposal_used', 'La propuesta ya no está pendiente.');
      const cells = body.cells ?? [];
      const scalar = v => v === null || ['string', 'number', 'boolean'].includes(typeof v);
      if (
        !Array.isArray(cells) ||
        cells.length > 2000 ||
        cells.some(
          c =>
            typeof c?.key !== 'string' ||
            typeof c.field !== 'string' ||
            c.field.length > 120 ||
            !scalar(c.value ?? null) ||
            (c.use !== undefined && c.use !== 'sheet' && c.use !== 'ai'),
        )
      )
        return bad(400, 'invalid_cells', 'cells must be a list of { key, field, value, use? }.');
      // Cells edited in the sheet since the proposal read them: keep the sheet's value, or write the proposal's over it.
      const sheet = Array.isArray(body.sheet)
        ? body.sheet
            .filter(c => typeof c?.key === 'string' && typeof c.field === 'string' && c.field.length <= 120 && ['sheet', 'proposal'].includes(c.use))
            .slice(0, 2000)
            .map(c => ({ ref: c.key, field: c.field, use: c.use }))
        : [];
      const remove = Array.isArray(body.remove) ? body.remove.filter(k => typeof k === 'string').slice(0, 100) : [];
      // «Marcar revisadas»: doubtful cells the person looked at and leaves as they are (or unmarks).
      const check = Array.isArray(body.check)
        ? body.check
            .filter(c => typeof c?.key === 'string' && typeof c.field === 'string' && c.field.length <= 120)
            .slice(0, 2000)
            .map(c => ({ ref: c.key, field: c.field, checked: c.checked !== false }))
        : [];
      const addEmpty = Array.isArray(body.add) ? body.add.filter(a => typeof a?.sheet === 'string').slice(0, 20) : [];
      // A rack deposit's rows follow its rack: Tube_ID and Tube_location go into its grid, Rack_ID and Sort are
      // refused, a row taken out stays out (depositRowEdits); their other cells are edited below as in any proposal.
      let rackRejected = [];
      if (isDeposit(proposal)) {
        const routed = depositRowEdits(proposal, user, cells, remove);
        if (routed.error) return bad(routed.status ?? 400, 'invalid_rack', routed.error);
        rackRejected = routed.rejected;
        cells.splice(0, cells.length, ...routed.cells);
        remove.splice(0, remove.length, ...routed.remove);
        if (routed.proposal) proposal = routed.proposal;
        if (proposal?.status !== 'pending') return bad(409, 'proposal_used', 'La propuesta ya no está pendiente.');
      }
      // A walk's row whose fate the person changed: the cells that fate decides follow (walkFates).
      const fates = await walkFates(proposal, cells);
      cells.push(...fates.cells);
      const ops = {
        // use: the buttons for the selected cells, "Valor de la hoja" (back to the sheet's value,
        // the assistant's kept aside) and "Valor de la IA" (the assistant's value again).
        set: cells.map(c => ({
          ref: c.key,
          values: {
            [c.field]:
              c.use === 'sheet'
                ? DROP
                : c.use === 'ai'
                  ? AI_VALUE
                  : typeof c.value === 'string'
                    ? clip(c.value, 2000)
                    : (c.value ?? null),
          },
          ...(c.before !== undefined && !c.use && scalar(c.before) ? { before: { [c.field]: c.before } } : {}),
        })),
        check,
        sheet,
        remove,
        addEmpty,
      };
      // The assistant (in its worker) may revise the proposal at the same moment: the person's cells
      // then go on the revision it saved, read again (a few times at most), so neither loses anything.
      let out;
      for (let tries = 1; ; tries++) {
        out = reviseChanges(withPageRows(parse(proposal.changes_json) ?? [], parse(proposal.page_json ?? 'null'), cells.map(c => c.key)), ops, {
          by: 'person',
          user,
        });
        fates.mark(out.changes);
        if (out.changes.length > rowCap(out.changes)) {
          const m = msg('Una propuesta tiene como máximo {n} filas', { n: rowCap(out.changes) });
          return { status: 409, body: { error: { code: 'too_many_rows', message: m.text, messageMsg: m.msg } } };
        }
        if (json(out.changes) === proposal.changes_json) break;
        const saved = saveRevision(proposal, out.changes, 'person', null, page);
        if (saved === null) return bad(409, 'proposal_used', 'La propuesta ya no está pendiente.');
        if (saved !== false) break;
        proposal = teamProposal(editMatch[1], user);
        if (proposal?.status !== 'pending') return bad(409, 'proposal_used', 'La propuesta ya no está pendiente.');
        if (tries >= 5) return bad(409, 'proposal_changed', 'La propuesta cambió mientras la editabas: vuelve a intentarlo.');
      }
      return {
        status: 200,
        body: { proposal: await listedOne(ownProposalListed(proposal.id)), rejected: [...rackRejected, ...out.rejected], overrode: out.overrode },
      };
    }
    // A rack deposit's fields, wells and corner changed in the sidebar (as rack_deposit changes them), and its files.
    // rack-changes: the tube-locations rows as an .xlsx to paste by hand; rack-by-hand: marked pasted (nothing written).
    const rackMatch = /^\/api\/chat\/proposals\/([0-9a-f-]{36})\/(rack|rack-files|rack-changes|rack-by-hand)$/.exec(path);
    if (rackMatch && method === 'POST') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot edit proposals.');
      const found = teamProposal(rackMatch[1], user);
      if (!found || !isDeposit(found)) return bad(404, 'not_found', 'Proposal not found.');
      if (found.status !== 'pending') return bad(409, 'proposal_used', 'La propuesta ya no está pendiente.');
      if (rackMatch[2] === 'rack-changes') {
        const made = depositChanges(found, user);
        if (made.error) return { status: 409, body: { error: { code: 'not_ready', message: made.error, details: { problems: made.problems ?? [] } } } };
        return { status: 200, body: { ...made, proposal: await listedOne(ownProposalListed(found.id)) } };
      }
      if (rackMatch[2] === 'rack-by-hand') {
        const done = depositByHand(found, user);
        if (done.error) return bad(done.status ?? 409, 'not_ready', done.error);
        return { status: 200, body: { ...done, proposal: await listedOne(ownProposalListed(found.id)) } };
      }
      if (rackMatch[2] === 'rack-files') {
        const made = await depositFiles(found, user, { drive: body.drive === true });
        if (made.error) return { status: 409, body: { error: { code: 'not_ready', message: made.error, details: { problems: made.problems ?? [] } } } };
        return { status: 200, body: { ...made, proposal: await listedOne(ownProposalListed(found.id)) } };
      }
      const saved = saveDeposit({ user, person: true, threadId: found.thread_id, proposals: [] }, found, (d, wellsOf, shown) => editDeposit(d, body ?? {}, wellsOf, shown), 'person');
      if (saved.error) return bad(saved.status ?? 400, 'invalid_rack', saved.error);
      return { status: 200, body: { proposal: await listedOne(ownProposalListed(found.id)) } };
    }
    // The sheet's rows a marker of the table stands for, opened with a click: whoever may see the proposal.
    const rowsMatch = /^\/api\/chat\/proposals\/([0-9a-f-]{36})\/rows$/.exec(path);
    if (rowsMatch && method === 'GET') {
      const proposal = teamProposal(rowsMatch[1], user);
      if (!proposal) return bad(404, 'not_found', 'Proposal not found.');
      return sheetRows(proposal, query);
    }
    // Monitoreo → Importar: a Wikiloc walk as a proposal (made again with the first CAM and tube while untouched).
    if (path === '/api/chat/proposals/from-walk' && method === 'POST') return walkProposal(body, user);
    // Escáner → «Crear propuesta de depósito»: a saved scan's confirmed racks as the person's rack deposit.
    if (path === '/api/chat/proposals/from-scan' && method === 'POST') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot propose edits.');
      const context = { threadId: namedThread(user, 'Escáner'), user, person: true, proposals: [] };
      const saved = createDepositFromScan(context, { ...body, proposal: body.proposalId });
      if (saved.stale) return scanConflict(saved.stale);
      if (saved.error)
        return { status: saved.status ?? 400, body: { error: { code: 'not_proposed', message: saved.error, ...(saved.errorMsg ? { messageMsg: saved.errorMsg } : {}), details: { issues: saved.issues ?? [] } } } };
      if (saved.created) insertMessage(context.threadId, 'assistant', `Depósito desde Escáner: ${saved.scan.id}`, [], [], context.proposals);
      return { status: saved.created ? 201 : 200, body: { proposal_id: saved.proposal, ...proposalLink(saved.proposal, saved.chat), deposit: saved.state.deposit, issues: saved.issues } };
    }
    // A collector new to the workbook, in Lists (Monitoreo → Importar).
    if (path === '/api/chat/proposals/new-collector' && method === 'POST') return collectorProposal(body, user);
    // Identificar's «En línea (servidor)»: one photo read by the AI Identifier, nothing kept (server/identify-photos.mjs).
    if (path === '/api/ai/identify-photo' && method === 'POST') return identifyPhoto(body);
    // The species in the walk's photos, read in the background: start (POST) and progress (GET).
    const walkIdsMatch = /^\/api\/chat\/walks\/([0-9a-f-]{36})\/identify$/.exec(path);
    if (walkIdsMatch && (method === 'GET' || method === 'POST')) {
      if (!walkIds) return bad(503, 'unavailable', 'Not available here.');
      if (method === 'POST' && !EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot do this.');
      const out = method === 'POST' ? walkIds.start(walkIdsMatch[1]) : walkIds.status(walkIdsMatch[1]);
      if (out.error) return bad(out.status || 400, 'not_found', out.error);
      return { status: 200, body: out };
    }
    // The obvious fixes of chosen issues as one proposal to confirm (the old Tablas → Revisión de datos list; kept for links and tools).
    if (path === '/api/chat/proposals/from-checks' && method === 'POST') {
      if (!Array.isArray(body.ids) || !body.ids.length || body.ids.length > 100)
        return bad(400, 'invalid_ids', 'Choose 1 to 100 issues.');
      const wanted = new Set(body.ids.map(String));
      const merged = new Map();
      const found = await freshIssues(store);
      for (const issue of found.issues) {
        if (!wanted.has(issue.id) || !issue.fix) continue;
        const change = merged.get(issue.fix.recordId) ?? { recordId: issue.fix.recordId, values: {}, notes: [] };
        Object.assign(change.values, issue.fix.values);
        change.notes.push(issue.problem);
        merged.set(issue.fix.recordId, change);
      }
      if (!merged.size) return bad(409, 'no_fixes', 'Those issues have no obvious fix, or were already fixed.');
      const threadId = namedThread(user, 'Revisión de datos');
      const context = { threadId, user, records: new Map(), sources: new Map(), results: [], proposals: [], applied: [] };
      const out = proposeChanges(
        {
          reason: tpl('Arreglos de la Revisión de datos'),
          changes: [...merged.values()].map(c => ({ recordId: c.recordId, values: c.values, note: c.notes.join(' · ') })),
        },
        context,
        { literal: true, found },
      );
      if (out.error) return bad(409, 'invalid_fix', out.error);
      insertMessage(threadId, 'assistant', 'Arreglos propuestos desde Revisión de datos', [], [], context.proposals);
      return { status: 201, body: out };
    }
    // "Preparar propuesta" in the Revisión tab: every agreed fix as one proposal to confirm.
    if (path === '/api/chat/proposals/from-review' && method === 'POST') {
      const found = await freshIssues(store);
      const agreed = agreedFixes(store, { kind: body.kind ? clip(body.kind, 300) : undefined, limit: 100 }, found);
      if (!agreed.fixes.length) return bad(409, 'no_fixes', 'No accepted fixes are waiting.');
      const merged = new Map();
      for (const f of agreed.fixes) {
        const change = merged.get(f.recordId) ?? { recordId: f.recordId, values: {}, notes: [] };
        Object.assign(change.values, f.values);
        change.notes.push(f.note);
        merged.set(f.recordId, change);
      }
      const threadId = namedThread(user, 'Revisión de datos');
      const context = { threadId, user, records: new Map(), sources: new Map(), results: [], proposals: [], applied: [] };
      const out = proposeChanges(
        {
          reason: tpl('Correcciones acordadas en Revisión'),
          changes: [...merged.values()].map(c => ({ recordId: c.recordId, values: c.values, note: c.notes.join(' · ') })),
          issueIds: agreed.fixes.map(f => f.issueId),
        },
        context,
        { literal: true, found },
      );
      if (out.error) return bad(409, 'invalid_fix', out.error);
      insertMessage(threadId, 'assistant', 'Correcciones acordadas en Revisión', [], [], context.proposals);
      return { status: 201, body: { ...out, fixes: agreed.fixes.length, tasks: agreed.tasks.length } };
    }
    // "Tell the assistant": the person's message about a proposal into the T3 chat it comes from, when the app
    // can send it there (server/t3tell.mjs); otherwise the page copies it for them to paste.
    const tellMatch = /^\/api\/chat\/proposals\/([0-9a-f-]{36})\/tell$/.exec(path);
    if (tellMatch && method === 'POST') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot edit proposals.');
      const proposal = teamProposal(tellMatch[1], user);
      if (!proposal) return bad(404, 'not_found', 'Proposal not found.');
      // Into the chat of whoever's proposal it is (a chat handed over: the message goes there as typed in it).
      const author = db.prepare('SELECT username FROM users WHERE id = ?').get(proposal.owner_id)?.username ?? user.username;
      const text = typeof body.text === 'string' ? body.text.trim() : '';
      if (!text || text.length > 4000) return bad(400, 'invalid_text', 'text must be 1 to 4000 characters.');
      const out = await tellChat({
        t3: config.t3,
        chats: t3,
        threadId: proposal.t3_thread || null,
        username: author,
        text,
        ...(config.t3Fetch ? { fetchImpl: config.t3Fetch } : {}),
      });
      return { status: 200, body: { ...out, chat: proposal.t3_thread || null } };
    }
    // The project account's space on Drive, for the «Fotos» tab's bar (null: no account set up, or Google not answering).
    if (path === '/api/chat/drive-space' && method === 'GET') {
      const space = EDITORS.includes(user.role) && photoLinks ? await photoLinks.space().catch(() => null) : null;
      return { status: 200, body: { space } };
    }
    // Photo_links from the «Fotos» tab, without the assistant: the folders it lists, and a reading of
    // all or some of them (a card of Cambios propuestos, the person's own, applied from the tab).
    if (path === '/api/photo-curation/summary' && method === 'GET') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot review the photos.');
      const out = await curationWork('summary', { ...query });
      return out.error ? bad(400, 'invalid_filter', out.error) : { status: 200, body: { ...out, sandboxDrive: config.driveSandbox === true } };
    }
    if (path === '/api/photo-curation/show' && method === 'POST') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot review the photos.');
      const context = { threadId: namedThread(user, 'Photo curation'), user, person: true };
      const out = await curationWork('show', { ...body }, context);
      return out.error ? bad(409, 'not_shown', out.error) : { status: 201, body: { ...out, proposalId: out.card } };
    }
    if (path === '/api/photo-links/folders' && method === 'GET') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot change the sheet.');
      if (!photoLinks) return bad(503, 'unavailable', 'Call it again in a moment.');
      return { status: 200, body: { folders: photoLinks.folders() } };
    }
    if (path === '/api/photo-links/read' && method === 'POST') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot change the sheet.');
      if (!photoLinks) return bad(503, 'unavailable', 'Call it again in a moment.');
      if (photoLinks.writing()) return bad(409, 'busy', 'Photo_links ya se está escribiendo: espera a que termine.');
      const names = value => (Array.isArray(value) ? value : []).map(v => String(v).trim()).filter(Boolean);
      const context = { threadId: namedThread(user, 'Photo_links'), user, person: true };
      const out = await photoLinks.run({ only: names(body.only), add: names(body.add) }, user, context);
      if (out.error) return bad(409, 'unavailable', out.error);
      return {
        status: 200,
        body: { proposalId: out.upToDate ? null : out.scan, upToDate: !!out.upToDate, notFound: out.foldersNotFound ?? [], notListed: out.notListed ?? [] },
      };
    }
    // Photos read on the server (server/drive-photos.mjs): a batch started from the «Fotos» tab, its rows
    // and pictures for its card, a person's corrections, «Aplicar» and «Descartar».
    if (path.startsWith('/api/drive-photos')) {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot change the photos.');
      if (!drivePhotos) return bad(503, 'unavailable', 'Call it again in a moment.');
      if (path === '/api/drive-photos/start' && method === 'POST') {
        const out = await drivePhotos.start({ folder: body.folder, all: body.all === true }, user, personContext(user));
        return out.error ? bad(409, 'not_started', out.error) : { status: 201, body: out };
      }
      const m = /^\/api\/drive-photos\/([0-9a-f-]{36})(?:\/(edit|apply|discard)|\/([\w-]{10,})\/(photo|envelope))?$/.exec(path);
      const batch = m && drivePhotos.batch(m[1]);
      if (!batch) return bad(404, 'not_found', 'No such batch.');
      if (m[3]) {
        const file = drivePhotos.picture(m[1], m[3], m[4]);
        if (!file) return bad(404, 'not_found', 'No picture kept.');
        return {
          status: 200,
          raw: await readFile(file),
          headers: { 'content-type': 'image/jpeg', 'cache-control': 'private, max-age=86400', 'x-content-type-options': 'nosniff', 'content-security-policy': 'sandbox; default-src none' },
        };
      }
      // The plan must use exactly the photo IDs and views the person reviewed.
      const revisionOf = rows => createHash('sha256').update(JSON.stringify(rows)).digest('hex');
      if (!m[2] && method === 'GET') {
        const rows = drivePhotos.rows(batch.id);
        return { status: 200, body: { batch: { id: batch.id, folder: batch.folder, status: batch.status, plan: batch.plan, error: batch.error }, rows, revision: revisionOf(rows) } };
      }
      if (method !== 'POST') return bad(405, 'method', 'POST');
      if (m[2] === 'edit') {
        const out = drivePhotos.edit({ batch: batch.id, changes: body.changes }, 'person');
        return out.error ? bad(409, 'not_changed', out.error) : { status: 200, body: out };
      }
      if (m[2] === 'apply') {
        if (body.revision !== revisionOf(drivePhotos.rows(batch.id)))
          return bad(409, 'photos_changed', 'Reload the photos and check their IDs before applying.');
        const out = await drivePhotos.apply(batch.id, user);
        return out.error ? bad(409, out.code ?? 'not_applied', out.error) : { status: 202, body: out };
      }
      return drivePhotos.discard(batch.id) ? { status: 200, body: { status: 'discarded' } } : bad(409, 'state', 'The batch is being read.');
    }
    // A fix a reading's card offers (rename to the names the sheets look up, remove copies, rename to the
    // likely ID): a plan of organize_photos on the person's own card, made only with its «Aplicar».
    if (path === '/api/photo-links/plan' && method === 'POST') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot change files.');
      if (!photoLinks) return bad(503, 'unavailable', 'Call it again in a moment.');
      const list = value => (Array.isArray(value) ? value.slice(0, 5000) : []);
      const out = await photoLinks.organize({ operations: list(body.operations), fix: list(body.fix) }, user, personContext(user));
      return out.error ? bad(409, 'not_planned', out.error) : { status: 201, body: { plan: out.plan, changes: out.changes } };
    }
    // The public sites' updates from the «Fotos» tab: how each went, and its buttons (update_websites without waiting).
    if (path === '/api/sites' && method === 'GET') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot update the sites.');
      if (!siteUpdates) return bad(503, 'unavailable', 'Call it again in a moment.');
      const out = await siteUpdates.run({ fresh: query.fresh === '1' }, user);
      return out.error ? bad(502, 'github', out.error) : { status: 200, body: { ...out, ready: siteUpdates.ready() } };
    }
    if (path === '/api/sites/update' && method === 'POST') {
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot update the sites.');
      if (!siteUpdates) return bad(503, 'unavailable', 'Call it again in a moment.');
      const out = await siteUpdates.run({ sites: body.sites, gbif: body.gbif === true }, user, { wait: false });
      return out.error ? bad(409, 'not_started', out.error) : { status: 200, body: out };
    }
    // A card of photo fixes (show_photo_fixes): «Aplicar» with the ones ticked and rejected.
    const refreshCuration = /^\/api\/chat\/proposals\/([0-9a-f-]{36})\/curation\/refresh$/.exec(path);
    if (refreshCuration && method === 'POST') {
      const proposal = teamProposal(refreshCuration[1], user);
      if (!proposal || parse(proposal.sync_json)?.type !== 'curation') return bad(404, 'not_found', 'Proposal not found.');
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot edit proposals.');
      return { status: 200, body: curation.refreshQueued(proposal) };
    }
    const curationMatch = /^\/api\/chat\/proposals\/([0-9a-f-]{36})\/curation\/apply$/.exec(path);
    if (curationMatch && method === 'POST') {
      const proposal = teamProposal(curationMatch[1], user);
      if (!proposal || parse(proposal.sync_json)?.type !== 'curation') return bad(404, 'not_found', 'Proposal not found.');
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot edit proposals.');
      if (!['pending', 'partial'].includes(proposal.status)) return bad(409, 'proposal_used', 'La propuesta ya no está pendiente.');
      const out = await curation.apply(proposal, body, user);
      return out.error ? bad(409, out.code ?? 'not_applied', out.error) : { status: 200, body: out };
    }
    // A reading of the photo folders (sync_photo_links): its rows, «Aplicar» and «Leer de nuevo».
    const syncMatch = /^\/api\/chat\/proposals\/([0-9a-f-]{36})\/photo-links\/(rows|apply|refresh|edit)$/.exec(path);
    if (syncMatch) {
      const proposal = teamProposal(syncMatch[1], user);
      if (!proposal || !isSync(proposal)) return bad(404, 'not_found', 'Proposal not found.');
      if (!photoLinks) return bad(503, 'unavailable', 'Call it again in a moment.');
      const [, id, what] = syncMatch;
      if (what === 'rows' && method === 'GET') {
        const rows = photoLinks.rows(id);
        const changes = photoLinks.changes(id);
        return rows ? { status: 200, body: { rows, ...(changes ? { changes } : {}) } } : bad(410, 'stale', 'Las carpetas se leyeron hace más de media hora: léelas de nuevo.');
      }
      if (method !== 'POST') return bad(405, 'method', 'POST');
      if (!EDITORS.includes(user.role)) return bad(403, 'forbidden', 'Your role cannot edit proposals.');
      const retryFiles = what === 'apply' && body.retry === true && parse(proposal.sync_json)?.type === 'files' && ['applied', 'partial'].includes(proposal.status);
      if (proposal.status !== 'pending' && !retryFiles) return bad(409, 'proposal_used', 'La propuesta ya no está pendiente.');
      if (what === 'edit') {
        const out = photoLinks.edit(id, body.cells, user);
        if (out.code === 'stale') return bad(410, 'stale', 'Las carpetas se leyeron hace más de media hora: léelas de nuevo.');
        return out.error ? bad(403, out.code, out.error) : { status: 200, body: out };
      }
      if (what === 'apply') {
        const out = await photoLinks.apply(id, user, { skip: body.skip, skipNew: body.skipNew, skipChanges: body.skipChanges, leaveOut: body.leaveOut, retry: body.retry });
        if (out.code === 'stale') return bad(410, 'stale', 'Las carpetas se leyeron hace más de media hora: léelas de nuevo.');
        if (out.code === 'busy') return bad(409, 'busy', 'Photo_links ya se está escribiendo: espera a que termine.');
        return out.error ? bad(409, out.code, out.error) : { status: 202, body: out };
      }
      const card = parse(proposal.sync_json) ?? {};
      if (card.type === 'files') return bad(409, 'no_refresh', 'Ask the assistant for the plan again.');
      const out = await photoLinks.refresh(id, { add: card.add, only: card.only }, user);
      if (out.code === 'busy') return bad(409, 'busy', 'Photo_links ya se está escribiendo: espera a que termine.');
      return out.error ? bad(409, out.code, out.error) : { status: 200, body: out };
    }
    const discardMatch = /^\/api\/chat\/proposals\/([0-9a-f-]{36})\/discard$/.exec(path);
    if (discardMatch && method === 'POST') {
      const proposal = teamProposal(discardMatch[1], user);
      if (!proposal) return bad(404, 'not_found', 'Proposal not found.');
      // A batch of photos read on the server: its pictures go with it.
      if (parse(proposal.sync_json)?.type === 'photos') drivePhotos?.discard(proposal.id);
      const to = discardProposal(proposal, 'person');
      return to
        ? { status: 200, body: { proposalId: discardMatch[1], status: to } }
        : bad(409, 'proposal_used', 'Proposal is no longer pending.');
    }
    const proposalMatch = /^\/api\/chat\/proposals\/([0-9a-f-]{36})\/apply$/.exec(path);
    if (proposalMatch && method === 'POST') {
      const proposal = teamProposal(proposalMatch[1], user);
      if (!proposal) return bad(404, 'not_found', 'Proposal not found.');
      if (isTable(proposal)) return bad(409, 'read_only_table', 'Una tabla del asistente solo se lee.');
      if (proposal.status === 'queued') return bad(409, 'proposal_used', 'Proposal is already waiting for Google: it is written when Google answers.');
      if (proposal.status !== 'pending') return bad(409, 'proposal_used', notPending(proposal));
      const requestId = typeof body.requestId === 'string' ? body.requestId : '';
      if (requestId.length < 8 || requestId.length > 120)
        return bad(400, 'request_id_required', 'A unique requestId of 8 to 120 characters is required.');
      if (body.indexes !== undefined && (!Array.isArray(body.indexes) || body.indexes.some(i => !Number.isInteger(i))))
        return bad(400, 'invalid_indexes', 'indexes must be a list of row numbers.');
      // One sheet's table applied (its own «Aplicar»): the other sheets' rows stay pending.
      if (body.sheets !== undefined && (!Array.isArray(body.sheets) || body.sheets.length > 20 || body.sheets.some(s => typeof s !== 'string')))
        return bad(400, 'invalid_sheets', 'sheets must be a list of sheet names.');
      // The rows were chosen on the revision the table showed: if the assistant changed it since, look again.
      if (body.revision !== undefined && Number(body.revision) !== proposal.revision)
        return bad(409, 'proposal_changed', 'La propuesta cambió mientras la revisabas: mira la tabla y vuelve a aplicar.');
      try {
        const doubtful = body.doubtful === 'confirm' || body.doubtful === 'skip' ? body.doubtful : null;
        const out = await applyProposal(proposal, user, { requestId, indexes: body.indexes, reason: body.reason, doubtful, sheets: body.sheets });
        // queued: Google does not answer; the save waits in the app and is written when it does (server/outbox.mjs).
        // pending: one sheet's rows written, the others' still to apply.
        return { status: ['applied', 'queued', 'pending'].includes(out.status) ? 200 : 409, body: out };
      } catch (cause) {
        const current = (parse(proposal.changes_json) ?? []).map(change => {
          const record = store.getRecord(change.recordId);
          return {
            recordId: change.recordId,
            version: record?.version ?? null,
            values: record ? Object.fromEntries(Object.keys(change.values).map(f => [f, record.values?.[f]])) : null,
          };
        });
        const status = db.prepare('SELECT status FROM ai_proposals WHERE id = ?').get(proposal.id)?.status;
        return {
          status: cause.status ?? 409,
          body: {
            error: {
              code: cause.code ?? 'apply_failed',
              message: clip(cause.message, 300),
              details: {
                proposalId: proposal.id,
                status,
                current,
                items: cause.details?.items?.slice(0, 20) ?? [],
                ...(cause.details?.doubtful ? { doubtful: cause.details.doubtful.length } : {}),
                ...(cause.details?.again ? { again: cause.details.again } : {}),
                ...(cause.details?.keptFromSheet ? { keptFromSheet: cause.details.keptFromSheet } : {}),
                ...(cause.details?.unreadable?.length ? { unreadable: cause.details.unreadable.length } : {}),
              },
            },
          },
        };
      }
    }
    if (path === '/api/ai/transcribe' && method === 'POST') {
      if (!ai.transcriptionModel)
        return bad(501, 'unsupported', 'Audio transcription is not configured. Use text entry.');
      const mime = String(body.mimeType ?? '');
      if (!/^audio\/(mpeg|mp3|mp4|m4a|ogg|wav|webm|flac)$/.test(mime))
        return bad(400, 'invalid_audio', 'Unsupported audio type.');
      const data = String(body.dataBase64 ?? '');
      if (!/^[A-Za-z0-9+/]+={0,2}$/.test(data) || data.length > 14_000_000)
        return bad(400, 'invalid_audio', 'Audio data is missing or too large.');
      const format = mime === 'audio/mpeg' ? 'mp3' : mime.split('/')[1];
      try {
        let text;
        if (ai.transcriptionMode === 'chat') {
          const response = await complete(
            ai,
            [
              {
                role: 'system',
                content:
                  'Transcribe the audio verbatim in its original language. Return only the transcript. Do not invent unclear words.',
              },
              {
                role: 'user',
                content: [
                  { type: 'text', text: 'Transcribe this field voice note verbatim.' },
                  { type: 'input_audio', input_audio: { data, format } },
                ],
              },
            ],
            [],
            ai.transcriptionModel,
          );
          text = response.content;
        } else if (String(ai.baseUrl).includes('openrouter.ai')) {
          const response = await providerFetch(ai, 'audio/transcriptions', {
            model: ai.transcriptionModel,
            input_audio: { data, format },
          });
          text = response.text;
        } else {
          const form = new FormData();
          form.set('model', ai.transcriptionModel);
          form.set('file', new Blob([Buffer.from(data, 'base64')], { type: mime }), `recording.${format}`);
          const response = await providerFetch(ai, 'audio/transcriptions', form, true);
          text = response.text;
        }
        if (typeof text !== 'string' || !text.trim()) throw new Error('Missing transcription');
        return { status: 200, body: { text, draft: true, requiresReview: true } };
      } catch {
        return bad(502, 'provider_error', 'Audio transcription failed. Try again or enter text.');
      }
    }
    if (path === '/api/ai/extract' && method === 'POST') {
      if (!ai.visionModel)
        return bad(501, 'unsupported', 'Image extraction is not configured. Enter the observation manually.');
      const mime = String(body.mimeType ?? '');
      if (!/^image\/(png|jpeg|webp)$/.test(mime)) return bad(400, 'invalid_image', 'Use PNG, JPEG, or WebP.');
      const data = String(body.dataBase64 ?? '');
      if (!/^[A-Za-z0-9+/]+={0,2}$/.test(data) || data.length > 14_000_000)
        return bad(400, 'invalid_image', 'Image data is missing or too large.');
      try {
        const answer = await complete(
          ai,
          [
            {
              role: 'system',
              content:
                'Transcribe visible text from this field note or label as a draft. Return JSON with keys text and uncertain. Do not guess specimen identity, taxon, sex, or biological outcome. If unclear, say so in uncertain. No record write is permitted.',
            },
            {
              role: 'user',
              content: [
                { type: 'text', text: clip(body.prompt || 'Extract visible text.', 500) },
                { type: 'image_url', image_url: { url: `data:${mime};base64,${data}` } },
              ],
            },
          ],
          [],
          ai.visionModel,
        );
        const raw = String(answer.content ?? '');
        const parsed = parse(raw.replace(/^```(?:json)?\s*|\s*```$/g, ''));
        return {
          status: 200,
          body: {
            text: clip(parsed?.text ?? raw, 12000),
            uncertain: parsed?.uncertain ?? [],
            draft: true,
            requiresReview: true,
          },
        };
      } catch {
        return bad(502, 'provider_error', 'Image extraction failed. Enter the observation manually.');
      }
    }
    return bad(404, 'not_found', 'Assistant route not found.');
  }
  /**
   * After each sync that read the sheets: the proposals in needs_review compared with them.
   * All their cells in the sheet: applied (written after all, or by hand); else the cells
   * that differ are kept (check_json) for get_proposal and the table.
   */
  function checkNeedsReview() {
    const rows = db.prepare("SELECT * FROM ai_proposals WHERE status = 'needs_review'").all();
    const out = { applied: [], differ: [] };
    for (const p of rows) {
      const changes = parse(p.changes_json) ?? [];
      // The rows its applies sent (all of them for a proposal from before applies were kept).
      const sent = changes.some(c => c.applied);
      const { cells, differ } = compareWithSheet(
        store,
        sent ? changes.map(c => (c.applied ? c : { ...c, context: true })) : changes,
        parse(p.created_json ?? 'null') ?? {},
      );
      if (!cells) continue;
      const at = now();
      if (!differ.length) {
        const written = sent ? appliedIndexes(changes) : changes.map((c, i) => (!c.context && Object.keys(c.values ?? {}).length ? i : -1)).filter(i => i >= 0);
        // One sheet's rows written after all, others still to apply: pending again.
        const applies = parse(p.applies_json ?? 'null') ?? [];
        const status = applies.at(-1)?.sheets && sheetsLeft(changes).length ? 'pending' : 'applied';
        const settled = applies.length ? json([...applies.slice(0, -1), { ...applies.at(-1), status: 'applied' }]) : (p.applies_json ?? null);
        db.prepare(
          "UPDATE ai_proposals SET status = ?, applied_at = ?, applied_json = ?, check_json = ?, applies_json = ?, updated_at = ? WHERE id = ? AND status = 'needs_review'",
        ).run(status, status === 'applied' ? at : null, json(written), json({ at, matched: cells, differ: [] }), settled, at, p.id);
        out.applied.push(p.id);
        console.log(`Proposal ${p.id}: every cell (${cells}) is in the sheet; marked ${status === 'applied' ? 'applied' : 'written, the rest pending'}`);
      } else {
        db.prepare('UPDATE ai_proposals SET check_json = ? WHERE id = ?').run(json({ at, matched: cells - differ.length, differ: differ.slice(0, 200), count: differ.length }), p.id);
        out.differ.push(p.id);
      }
      changed(p.owner_id);
    }
    return out;
  }
  const stopWatching = inWorker ? null : store.watchSyncs?.(status => {
    if (status?.state === 'error') return;
    try {
      checkNeedsReview();
    } catch (e) {
      console.error('needs_review check:', e.message);
    }
  });

  /**
   * One photo read by the AI Identifier, nothing kept (server/identify-photos.mjs identifyUpload): the team's
   * «En línea (servidor)» (priority 0) and visitors' photos (server/visitor-identify.mjs, priority 1). null in a worker.
   */
  function identifyPhoto(body, { priority = 0, signal = null, ticket = null } = {}) {
    return identifyUpload({
      identifier,
      body,
      priority,
      signal,
      ticket,
      scratch: config.identifyScratch ?? join(tmpdir(), 'ithomiini-identify'),
      sides: async () => (config.identifierDir ? headSides(join(config.identifierDir, MODELS.find(m => m.role === 'head-meta').path)) : null),
    });
  }

  return {
    handle,
    mcp,
    tools: mcpTools,
    identifyPhoto: inWorker ? null : identifyPhoto,
    /** The app's one AI Identifier (server/identifier.mjs: its queue, standing, status), null in a worker. */
    identifier: inWorker ? null : identifier,
    t3,
    sheetsCopy,
    /** The batches open in people's «Fotos» tabs (null in a worker). */
    renamePhotos,
    /** The weekly meeting's document proposals (null in a worker). */
    meetingDocs,
    /** Whether a Drive file is one of the rows of a photo card (a Photo_links reading or a plan) the person can see: its photo is shown beside the card's table. */
    cardHasFile(cardId, fileId, user) {
      const proposal = user && owner(user) ? teamProposal(String(cardId), user) : null;
      if (!proposal || !isSync(proposal) || !photoLinks) return false;
      return (photoLinks.rows(proposal.id) ?? []).some(r => r.file === fileId || fileOfUrl(r.url) === fileId);
    },
    checkNeedsReview,
    /** A worker's word that a person's proposals changed: their pages waiting for the list are woken. */
    notifyChanged: (ownerId, page = null) => changed(ownerId, page),
    /** The views' worker's builder of listedViews, or null to build them here. */
    useViews(builder) {
      views = builder;
    },
    listedViews,
    /** The photo archive's summary and cards, as a tools worker does them for the app. */
    curation: curationHere,
    /** Who does them for the app's requests (null: here). */
    useCuration(work) {
      curationAway = work;
    },
    close() {
      stopWatching?.();
      renamePhotos?.close();
      identifier?.close();
      sheetsCopy?.close();
      queries?.close();
    },
  };
}
