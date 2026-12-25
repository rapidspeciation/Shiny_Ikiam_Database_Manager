// Photo_links kept up to date from Google Drive: the rows the sheet's script «📷 Photo Database
// Tools» writes (list_google_drive_files.gs, in the Wings Gallery's repository), worked out here
// from one reading of the photo folders (server/drive.mjs), so the app can write them.
//
// The sheet lists every folder and file under its listed folders: the Folder rows whose Full Path
// is a single name (the folders the script was run on), with everything below them except folders
// named …_temp. One row per file name: Photo_dorsal and Photo_ventral look a photo up by its name
// (<CAM_ID>d.JPG, <CAM_ID>v.JPG), so a second file of the same name would never be reached.
//
// A row is its Drive file (the ID in its URL), so a file renamed or moved in Drive keeps its row:
//  - renamed, moved, another owner or size → the row's cells follow;
//  - deleted, with a file of the same name now in the listed folders (photos uploaded again,
//    copies made by another account) → the row takes the new file's link;
//  - deleted otherwise → the row is emptied;
//  - new files and folders → rows at the end, a folder's row before its files.
// Files named …_todelete are left out, as are the folders named …_temp.

import { FOLDER, driveTree } from './drive.mjs';
import { wingProblem, wingSides } from './photodata.mjs';

export const SHEET = 'Photo_links';
const FIELDS = ['Full Path', 'Name', 'Type', 'Capture Date', 'URL', 'Date', 'Description', 'Size KB', 'Owner Email'];
/** What the sheet's script leaves in the last row while and after it runs. */
const STATUS_ROW = /^\s*(?:⏳|🛑|✓)/u;
const SET_ASIDE = /_temp$/i;
const TO_DELETE = /_todelete$/i;
const PHOTO = /\.(jpe?g|png|heic|heif|jfif)$/i;
const RAW = /\.(cr2|cr3|orf|nef|arw|dng|raf|rw2|pef|tiff?)$/i;
/** Rows whose file the listing lacks, asked one by one whether they still exist (the rest is left as it is). */
const LOOKUPS = 1000;
const EXAMPLES = 6;

const blank = v => v === null || v === undefined || String(v).trim() === '';
const lower = v => String(v ?? '').toLowerCase();

/** The Drive ID in a Photo_links URL (a file's …/file/d/<id>/view, a folder's …/folders/<id>). */
export function driveIdOf(url) {
  const m = /\/d\/([\w-]{20,})|\/folders\/([\w-]{20,})|[?&]id=([\w-]{20,})/.exec(String(url ?? ''));
  return m ? m[1] || m[2] || m[3] : null;
}

/** Names in the order a person reads them (CAM2 before CAM10); one collator, as a comparison each would be slow. */
const NAME_ORDER = new Intl.Collator('en', { numeric: true }).compare;

const SHEETS_EPOCH = Date.UTC(1899, 11, 30);
const formatters = new Map();
/** A moment as the sheet's date-time number, in the workbook's time zone (as Apps Script writes a Date). */
export function sheetSerial(ms, timeZone) {
  // The zone's offset, worked out once a quarter of an hour (zones change it on the quarter hour at most):
  // thousands of files' dates in a reading.
  const quarter = Math.floor(ms / 900_000);
  const key = `${timeZone}|${quarter}`;
  let offset = offsets.get(key);
  if (offset === undefined) {
    const start = quarter * 900_000;
    offset = zoneTime(start, timeZone) - start;
    if (offsets.size > 20_000) offsets.clear();
    offsets.set(key, offset);
  }
  return (ms + offset - SHEETS_EPOCH) / 86_400_000;
}
const offsets = new Map();
/** A moment as the clock shows it in a time zone, as a UTC moment. */
function zoneTime(ms, timeZone) {
  let format = formatters.get(timeZone);
  if (!format)
    formatters.set(
      timeZone,
      (format = new Intl.DateTimeFormat('en-US', {
        timeZone,
        hourCycle: 'h23',
        year: 'numeric',
        month: 'numeric',
        day: 'numeric',
        hour: 'numeric',
        minute: 'numeric',
        second: 'numeric',
      })),
    );
  const p = Object.fromEntries(format.formatToParts(new Date(ms)).map(x => [x.type, Number(x.value)]));
  return Date.UTC(p.year, p.month - 1, p.day, p.hour, p.minute, p.second) + (ms % 1000);
}
/**
 * The camera's capture time ("2026:05:06 20:15:28") as the script writes it: read as if it were
 * UTC, then shown in the workbook's zone. Kept the same, so old and new rows sort together.
 */
export function captureSerial(time, timeZone) {
  const m = /(\d{4}):(\d{2}):(\d{2}) (\d{2}):(\d{2}):(\d{2})/.exec(String(time ?? ''));
  return m ? sheetSerial(Date.UTC(+m[1], m[2] - 1, +m[3], +m[4], +m[5], +m[6]), timeZone) : null;
}

const isFolder = item => item.mimeType === FOLDER;
const sizeKb = item => (isFolder(item) ? 0 : (Number(item.size) || 0) / 1024);
const owner = item => item.owners?.[0]?.emailAddress ?? null;
const sameSize = (a, b) => Math.abs((Number(a) || 0) - (Number(b) || 0)) < 0.01;

/** A file name as a specimen photo's: { id, view, extra, ext } ("CAM077884_D 2.jpg" → CAM077884, d, 2), or null. */
export function specimenName(name) {
  const dot = String(name ?? '').lastIndexOf('.');
  if (dot <= 0) return null;
  const m = /^(.*?\d)[\s_-]*([dv])[\s_-]*(\d*)$/i.exec(name.slice(0, dot).trim());
  return m ? { id: m[1], view: m[2].toLowerCase(), extra: m[3], ext: name.slice(dot + 1) } : null;
}
/** The database's ID a name's ID stands for: itself, or without separators, or with the letter O of "CAMO…" as a zero. */
export function knownId(id, ids) {
  const tries = [id, id.replace(/[\s_-]+/g, ''), id.replace(/[\s_-]+/g, '').replace(/^CAM[O0-9]+$/i, s => s.replace(/O/gi, '0'))];
  return tries.map(t => t.toUpperCase()).find(t => ids.has(t)) ?? null;
}

/**
 * The name the sheets look up for a photo named `name`: <ID><d|v><extra>.JPG with the ID as the
 * workbook has it (`ids`: its IDs in capitals); the name itself when it is that already (capitals
 * aside), null when it names no specimen of the workbook. Another format than JPEG keeps its ending.
 */
export function rightName(name, ids) {
  const parsed = PHOTO.test(name) ? specimenName(name) : null;
  const id = parsed ? knownId(parsed.id, ids) : null;
  if (!id) return null;
  const right = `${id}${parsed.view}${parsed.extra}.${/^jpe?g$/i.test(parsed.ext) ? 'JPG' : parsed.ext}`;
  return right.toUpperCase() === String(name).toUpperCase() ? name : right;
}

/**
 * What Photo_links needs to match Drive.
 *  - rows: the sheet's rows [{ id, row, values }], in row order.
 *  - items: the Drive items (driveTree: Map id → item with `parent`).
 *  - home: the folder holding the listed folders (its other folders are offered as not listed yet).
 *  - add: Drive IDs of folders to start listing.
 *  - scope: when only some folders' files were read, those folders' IDs: the rest of the sheet is left as it is.
 *  - lookups: Map Drive ID → drive.get's answer, for rows whose file `items` lacks (`unknown` in the answer).
 *  - ids: the specimens of the database, Map ID (in capitals) → { date, country } (specimens(); a Set of IDs
 *    will do): the new photos are checked against them (checkPhotos).
 *  - wings: the wing models' reading of the photos (server/photodata.mjs wingSides): every photo of the folders
 *    read whose wings show the other side than its name's d/v, or that is turned, is flagged (wingSide, wingTurned).
 * Answers { edits, creates, display, unknown, summary }: `edits` [{ id, values, expected }] and `creates`
 * [{ module, values, folder }] as server/batch.mjs takes them; `display`, one line per new row (as `creates`)
 * and then per edit, as the panel lists them.
 */
export function planPhotoLinks({
  rows,
  items,
  home = null,
  add = [],
  scope = null,
  lookups = new Map(),
  ids = new Set(),
  timeZone = 'Europe/London',
  wings = null,
}) {
  const info = ids instanceof Map ? ids : new Map([...ids].map(id => [id, {}]));
  const status = [];
  const listed = new Map();
  // Rows of a file another row lists already.
  const twins = [];
  let repeated = 0;
  let unread = 0;
  for (const r of rows) {
    const id = driveIdOf(r.values.URL);
    if (id) {
      if (listed.has(id)) {
        repeated++;
        twins.push([id, r]);
      } else listed.set(id, r);
    } else if (STATUS_ROW.test(r.values['Full Path'] ?? '') && blank(r.values.Name)) status.push(r);
    else if (FIELDS.some(f => !blank(r.values[f]))) unread++;
  }

  const roots = new Set(add.filter(id => items.has(id) && isFolder(items.get(id))));
  for (const [id, r] of listed)
    if (r.values.Type === 'Folder' && !String(r.values['Full Path'] ?? '').includes('/') && items.has(id) && isFolder(items.get(id)))
      roots.add(id);

  // Where a folder is listed: under its nearest listed folder, by the path from it.
  const places = new Map();
  const placeOf = folderId => {
    if (places.has(folderId)) return places.get(folderId);
    const folder = items.get(folderId);
    let out = null;
    if (folder && roots.has(folderId)) out = { root: folderId, path: folder.name };
    else if (folder && folder.parent && !SET_ASIDE.test(folder.name)) {
      places.set(folderId, null);
      const up = placeOf(folder.parent);
      out = up && { root: up.root, path: `${up.path}/${folder.name}` };
    }
    places.set(folderId, out);
    return out;
  };
  const pathOf = item => {
    if (isFolder(item)) return placeOf(item.id)?.path ?? null;
    const place = item.parent ? placeOf(item.parent) : null;
    return place ? `${place.path}/${item.name}` : null;
  };
  const wholePath = item => {
    const parts = [];
    for (let f = item; f; f = f.parent ? items.get(f.parent) : null) parts.unshift(f.name);
    return parts.join('/');
  };
  const inScope = item => !scope || scope.has(isFolder(item) ? item.id : item.parent);
  const cells = (item, path) => ({
    'Full Path': path,
    Name: item.name,
    Type: isFolder(item) ? 'Folder' : 'File',
    'Capture Date': captureSerial(item.imageMediaMetadata?.time, timeZone),
    URL: item.webViewLink,
    Date: item.createdTime ? sheetSerial(Date.parse(item.createdTime), timeZone) : null,
    Description: item.description || null,
    'Size KB': sizeKb(item),
    'Owner Email': owner(item),
  });

  const edits = [];
  const edited = [];
  const edit = (r, values, kind, shown = {}) => {
    const changed = Object.fromEntries(Object.entries(values).filter(([f, v]) => !same(f, r.values[f], v)));
    if (!Object.keys(changed).length) return false;
    // its folder: where the file is now (an emptied row: where it was), to apply a folder's changes or leave them
    // (the script's status lines hold text there, not a path: no folder; nor a row the script wrote one into)
    const where = values['Full Path'] ?? r.values['Full Path'];
    const folder = kind === 'status' || STATUS_ROW.test(where ?? '') ? '' : dirOf(where);
    edits.push({ id: r.id, row: r.row, kind, folder, values: changed, expected: Object.fromEntries(Object.keys(changed).map(f => [f, r.values[f] ?? null])) });
    if (kind !== 'status')
      edited.push({
        change: kind,
        row: r.row,
        folder,
        name: values.Name ?? r.values.Name ?? '',
        // its file, to see it beside the card's table (not one deleted on Drive)
        ...(kind !== 'remove' && (values.URL ?? r.values.URL) ? { url: values.URL ?? r.values.URL } : {}),
        // what a row that keeps its file changes: its owner or size, before → after
        ...(kind === 'details' ? { detail: Object.keys(changed).map(f => `${f}: ${shownValue(r.values[f])} → ${shownValue(changed[f])}`).join('; ') } : {}),
        ...shown,
      });
    return true;
  };
  const summary = {
    renamed: [],
    moved: 0,
    details: 0,
    relinked: [],
    removed: [],
    elsewhere: 0,
    unchecked: 0,
    outside: 0,
    repeated,
    unread,
    statusRows: status.length,
  };
  for (const r of status) edit(r, { 'Full Path': null }, 'status');

  /** In a …_temp folder of a listed folder. */
  const inTemp = item => {
    for (let f = item.parent ? items.get(item.parent) : null; f; f = f.parent ? items.get(f.parent) : null) {
      if (placeOf(f.id)) return false;
      if (SET_ASIDE.test(f.name) && f.parent && placeOf(f.parent)) return true;
    }
    return false;
  };
  // Rows whose file Drive still has.
  const missing = [];
  const aside = new Set();
  const emptied = new Set();
  // With only some folders read, a row's file can be missing only when the row was listed in one of them.
  const scopePaths = scope ? new Set([...scope].map(id => placeOf(id)?.path).filter(Boolean)) : null;
  for (const [id, r] of listed) {
    const item = items.get(id);
    if (!item) {
      if (!scopePaths || scopePaths.has(dirOf(r.values['Full Path']))) missing.push([id, r]);
      continue;
    }
    if (!inScope(item)) continue;
    // Set aside since it was listed (named …_todelete, or moved into a …_temp folder): as a deleted file,
    // its row takes the file of that name left in the listed folders, or is emptied.
    if (!isFolder(item) && (TO_DELETE.test(item.name) || inTemp(item))) {
      aside.add(id);
      missing.push([id, r]);
      continue;
    }
    const path = pathOf(item);
    if (!path) {
      summary.outside++;
      continue;
    }
    const renamed = r.values.Name !== item.name;
    // A path written from a folder further down (the script run on a subfolder) is still right.
    const whole = `/${wholePath(item)}`;
    const moved = !renamed && !whole.endsWith(`/${r.values['Full Path']}`);
    const detail = lower(r.values['Owner Email']) !== lower(owner(item)) || (!isFolder(item) && !sameSize(r.values['Size KB'], sizeKb(item)));
    if (!renamed && !moved && !detail) continue;
    edit(
      r,
      { ...(renamed || moved ? { 'Full Path': path, Name: item.name } : {}), 'Size KB': sizeKb(item), 'Owner Email': owner(item) },
      renamed ? 'rename' : moved ? 'move' : 'details',
      renamed ? { from: r.values.Name } : {},
    );
    if (renamed) summary.renamed.push({ row: r.row, from: r.values.Name, to: item.name });
    else if (moved) summary.moved++;
    else summary.details++;
  }

  // Files of the listed folders without a row, by name.
  const taken = new Set();
  const relinkedTo = new Map();
  const free = new Map();
  for (const item of items.values()) {
    if (listed.has(item.id) || isFolder(item) || TO_DELETE.test(item.name) || !pathOf(item)) continue;
    const key = lower(item.name);
    if (!free.has(key)) free.set(key, []);
    free.get(key).push(item);
  }
  // Rows whose file the listing lacks: linked to a file of the same name now in the folders read (photos
  // uploaded again, copies another account made of them), or emptied once Drive says the file is gone
  // (asked only for those without one: about 35 files a second).
  const unknown = [];
  for (const [id, r] of missing) {
    const found = aside.has(id) ? { gone: true } : lookups.get(id);
    // By the name it had before it was set aside (the sheet's script lists a file again as …_todelete).
    const again = r.values.Type === 'File' ? free.get(lower(String(r.values.Name ?? '').replace(TO_DELETE, '')))?.find(f => !taken.has(f.id)) : null;
    if (again && !aside.has(again.id)) {
      taken.add(again.id);
      relinkedTo.set(r.id, again.id);
      const { Name: name, Type: _type, ...link } = cells(again, pathOf(again));
      // The copy's name where the row had another (…_todelete): the name the sheets look up.
      edit(r, { ...link, ...(lower(name) === lower(r.values.Name) ? {} : { Name: name }) }, 'relink');
      summary.relinked.push({ row: r.row, name: r.values.Name });
      continue;
    }
    if (found === undefined) {
      unknown.push(id);
      summary.unchecked++;
    } else if (found === null) summary.unchecked++;
    else if (found.gone) {
      edit(r, Object.fromEntries(FIELDS.map(f => [f, null])), 'remove');
      emptied.add(r.id);
      summary.removed.push({ row: r.row, path: r.values['Full Path'] });
    } else summary.elsewhere++;
  }

  // Photos listed twice (Photo_dorsal and Photo_ventral take the first row of a name; the Wings Gallery
  // and the maps show each row): a second row of the same file is emptied; of two files of one name, the
  // row of a copy (the same size and moment taken) is emptied, the one in the folder of the butterfly's
  // country kept; two different photos of one name are left for a person (one is misnamed, or the ID
  // was used twice). In a reading of some folders, only names with a row in them.
  const twice = { sameFile: 0, copies: [], different: [] };
  const empty = (r, kind) => {
    if (edit(r, Object.fromEntries(FIELDS.map(f => [f, null])), kind)) emptied.add(r.id);
  };
  for (const [id, r] of twins) {
    if (emptied.has(r.id) || (scopePaths && !scopePaths.has(dirOf(r.values['Full Path'])))) continue;
    if (listed.get(id) && !emptied.has(listed.get(id).id)) {
      empty(r, 'duplicate');
      twice.sameFile++;
    }
  }
  {
    const latest = new Map(edits.map(e => [e.id, e.values]));
    const now = r => ({ ...r.values, ...(latest.get(r.id) ?? {}) });
    const byName = new Map();
    for (const r of rows) {
      if (emptied.has(r.id) || r.values.Type !== 'File' || !driveIdOf(r.values.URL)) continue;
      const v = now(r);
      if (blank(v.Name) || TO_DELETE.test(String(v.Name))) continue;
      const key = lower(v.Name);
      (byName.get(key) ?? byName.set(key, []).get(key)).push({ r, v });
    }
    const kb = v => Math.round(Number(v['Size KB']) || 0);
    const taken = v => (typeof v['Capture Date'] === 'number' ? Math.round(v['Capture Date'] * 86_400) : null);
    for (const group of byName.values()) {
      if (group.length < 2) continue;
      if (scopePaths && !group.some(({ v }) => scopePaths.has(dirOf(v['Full Path'])))) continue;
      const shown = group.map(({ r, v }) => ({ row: r.row, path: v['Full Path'], url: v.URL, kb: kb(v) }));
      const copies = group.every(({ v }) => kb(v) === kb(group[0].v) && taken(v) === taken(group[0].v));
      if (!copies) {
        twice.different.push({ name: group[0].v.Name, rows: shown });
        continue;
      }
      // Kept: the row in the folder named after the butterfly's country, else the first.
      const parsed = specimenName(group[0].v.Name);
      const country = lower(info.get(parsed ? (knownId(parsed.id, info) ?? '') : '')?.country ?? '').replace(/\s+/g, '');
      const fits = ({ v }) => !!country && lower(v['Full Path']).replace(/[\s_]+/g, '').includes(country);
      const keep = group.find(fits) ?? group[0];
      for (const g of group) if (g !== keep) empty(g.r, 'duplicate');
      twice.copies.push({ name: group[0].v.Name, kept: keep.v['Full Path'], emptied: group.filter(g => g !== keep).map(g => g.v['Full Path']) });
    }
  }
  summary.listedTwice = twice;

  // Names the sheet holds once the edits are in, and the butterflies' views they stand for.
  const names = new Map();
  const views = new Set();
  const renamedTo = new Map(edits.filter(e => e.values.Name).map(e => [e.id, e.values.Name]));
  const seeView = name => {
    const parsed = PHOTO.test(name) ? specimenName(name) : null;
    const id = parsed && !parsed.extra ? knownId(parsed.id, info) : null;
    if (id) views.add(`${id}|${parsed.view}`);
  };
  // Every photo of a butterfly, listed or not, by its ID as written: where it is (checkPhotos: an ID in two folders).
  const where = new Map();
  const seePhoto = (name, folder, size, capture) => {
    const id = PHOTO.test(name) ? writtenId(specimenName(name)) : null;
    if (!id) return;
    if (!where.has(id)) where.set(id, []);
    where.get(id).push({ folder, size, capture });
  };
  const relinks = new Map(edits.filter(e => e.kind === 'relink').map(e => [e.id, e]));
  for (const r of rows) {
    if (emptied.has(r.id) || r.values.Type !== 'File') continue;
    const name = renamedTo.get(r.id) ?? r.values.Name;
    if (blank(name)) continue;
    // the listed file, and what the sheet says of it (a file outside the folders read is compared by those)
    if (!names.has(lower(name)))
      names.set(lower(name), { id: relinkedTo.get(r.id) ?? driveIdOf(r.values.URL), path: r.values['Full Path'], kb: r.values['Size KB'], capture: r.values['Capture Date'] });
    seeView(String(name));
    const again = relinks.get(r.id);
    seePhoto(String(name), dirOf(again?.values['Full Path'] ?? r.values['Full Path']), again?.values['Size KB'] ?? r.values['Size KB'], again?.values['Capture Date'] ?? r.values['Capture Date']);
  }

  // New rows: each listed folder in the order Drive was read, its own row first, then its files by name.
  const creates = [];
  const display = [];
  const byFolder = [];
  const newFolders = [];
  const sameName = { copies: 0, different: 0, examples: [] };
  let leftOut = 0;
  // the …_todelete files by folder, and whether the file of the plain name is beside them (copied, to be deleted)
  const toDelete = new Map();
  const added = [];
  const children = new Map();
  for (const item of items.values()) {
    if (!item.parent) continue;
    if (!children.has(item.parent)) children.set(item.parent, []);
    children.get(item.parent).push(item);
  }
  const byName = (a, b) => NAME_ORDER(a.name, b.name);
  for (const folder of items.values()) {
    if (!isFolder(folder) || !inScope(folder)) continue;
    const place = placeOf(folder.id);
    if (!place) continue;
    let count = 0;
    // a folder not listed yet: its own row is one of its new rows
    if (!listed.has(folder.id)) {
      count++;
      creates.push({ module: SHEET, values: cells(folder, place.path), folder: place.path });
      display.push({ change: 'folder', folder: place.path, name: folder.name });
      newFolders.push(place.path);
    }
    const files = (children.get(folder.id) || []).filter(f => !isFolder(f));
    for (const file of files.sort(byName)) {
      if (listed.has(file.id) || taken.has(file.id)) continue;
      if (TO_DELETE.test(file.name)) {
        leftOut++;
        const t = toDelete.get(place.path) ?? toDelete.set(place.path, { folder: place.path, files: 0, kb: 0, noCopy: [] }).get(place.path);
        t.files++;
        t.kb += sizeKb(file);
        const plain = lower(file.name.replace(TO_DELETE, ''));
        if (!files.some(f => lower(f.name) === plain) && t.noCopy.length < EXAMPLES) t.noCopy.push(file.name);
        continue;
      }
      seePhoto(file.name, place.path, sizeKb(file), captureSerial(file.imageMediaMetadata?.time, timeZone));
      const key = lower(file.name);
      if (names.has(key)) {
        const known = names.get(key);
        const first = items.get(known.id);
        // read with the others, by its size and moment taken; outside the folders read, by what the sheet says
        const copy = first
          ? sameSize(first.size, file.size) && (first.imageMediaMetadata?.time ?? '') === (file.imageMediaMetadata?.time ?? '')
          : known.kb !== undefined &&
            Math.abs((Number(known.kb) || 0) - sizeKb(file)) < 0.05 &&
            (blank(known.capture) || Math.abs(Number(known.capture) - (Number(captureSerial(file.imageMediaMetadata?.time, timeZone)) || 0)) < 1e-6);
        if (copy) sameName.copies++;
        else if (++sameName.different <= EXAMPLES) sameName.examples.push({ name: file.name, in: place.path, listed: first ? pathOf(first) : (known.path ?? null) });
        continue;
      }
      names.set(key, { id: file.id });
      seeView(file.name);
      creates.push({ module: SHEET, values: cells(file, `${place.path}/${file.name}`), folder: place.path });
      display.push({ change: 'new', folder: place.path, name: file.name, taken: takenText(file), url: file.webViewLink, file: file.id });
      added.push(file);
      count++;
    }
    if (count) byFolder.push({ folder: place.path, new: count, files: files.length });
  }

  // Folders not listed: those beside the listed ones (offered), and the …_temp ones inside them (set aside).
  const notListed = [];
  const setAside = [];
  if (!scope) {
    const groups = new Map();
    const groupOf = folderId => {
      if (groups.has(folderId)) return groups.get(folderId);
      const folder = items.get(folderId);
      let out = null;
      if (folder && !placeOf(folderId)) {
        groups.set(folderId, null);
        if (SET_ASIDE.test(folder.name) && folder.parent && placeOf(folder.parent)) out = { kind: 'aside', id: folderId };
        else if (home && folder.parent === home) out = { kind: 'beside', id: folderId };
        else if (folder.parent) out = groupOf(folder.parent);
      }
      groups.set(folderId, out);
      return out;
    };
    const tallies = new Map();
    for (const item of items.values()) {
      if (isFolder(item) || !item.parent) continue;
      const group = groupOf(item.parent);
      if (!group) continue;
      const t = tallies.get(group.id) ?? tallies.set(group.id, { kind: group.kind, files: 0, photos: 0, named: 0 }).get(group.id);
      t.files++;
      if (!PHOTO.test(item.name)) continue;
      t.photos++;
      const parsed = specimenName(item.name);
      if (parsed && knownId(parsed.id, info)) t.named++;
    }
    const folderPath = id => {
      const parts = [];
      for (let f = items.get(id); f && f.id !== home; f = f.parent ? items.get(f.parent) : null) parts.unshift(f.name);
      return parts.join('/');
    };
    for (const [id, t] of tallies) {
      if (t.kind === 'aside') setAside.push({ folder: pathOf(items.get(items.get(id).parent)) + '/' + items.get(id).name, files: t.files });
      else if (t.named) notListed.push({ folder: folderPath(id), id, files: t.files, photos: t.photos, namedAsSpecimens: t.named });
    }
    notListed.sort((a, b) => b.namedAsSpecimens - a.namedAsSpecimens);
  }

  const checked = checkPhotos({
    added,
    info,
    views,
    where,
    place: file => ({ folder: placeOf(file.parent)?.path ?? '', size: sizeKb(file), capture: captureSerial(file.imageMediaMetadata?.time, timeZone) }),
    photosIn: folderId => (children.get(folderId) || []).filter(f => !isFolder(f) && PHOTO.test(f.name) && !TO_DELETE.test(f.name)),
    folderOf: file => placeOf(file.parent)?.path ?? '',
  });
  // What the wing models read on the photos of the folders read (listed before or new): the other side than the
  // name's d/v (a d and a v swapped, or both photos of one side), or the photo turned.
  const wingChecks = { wingSide: { count: 0, examples: [] }, wingTurned: { count: 0, examples: [] } };
  if (wings)
    for (const item of items.values()) {
      if (isFolder(item) || !item.parent || !inScope(item) || !PHOTO.test(item.name) || TO_DELETE.test(item.name)) continue;
      const place = placeOf(item.parent);
      if (!place) continue;
      const byName = (wings.byName.get(item.name.replace(/\.[a-z0-9]+$/i, '').toUpperCase()) ?? []).filter(w => !w.fileId);
      const problem = wingProblem(wings.byFile.get(item.id) ?? (byName.length === 1 ? byName[0] : null), item.name);
      if (!problem) continue;
      const flagWith = (kind, detail) => {
        if (!checked.flags.has(item.id)) checked.flags.set(item.id, []);
        checked.flags.get(item.id).push({ kind, ...detail });
        wingChecks[kind].count++;
        if (wingChecks[kind].examples.length < EXAMPLES) wingChecks[kind].examples.push({ name: item.name, in: place.path, url: item.webViewLink, ...detail });
      };
      if (problem.side) flagWith('wingSide', { side: problem.side, ...(problem.pair ? { pair: problem.pair } : {}) });
      if (problem.turn) flagWith('wingTurned', { turn: problem.turn, degrees: problem.degrees });
    }
  for (const line of display) {
    const flags = line.file ? checked.flags.get(line.file) : null;
    if (flags?.length) line.checks = flags;
    delete line.file;
  }

  // Photos turned unlike the rest of their session: the renamed photos of a folder taken on one day share one turn
  // (the Rename Photos app, or the older one, gave a batch one tag); one whose tag says otherwise shows turned.
  const turned = [];
  for (const item of items.values()) {
    if (!isFolder(item) || !inScope(item)) continue;
    const place = placeOf(item.id);
    if (!place) continue;
    const days = new Map();
    for (const f of children.get(item.id) || []) {
      if (isFolder(f) || !/\.jpe?g$/i.test(f.name) || TO_DELETE.test(f.name) || !specimenName(f.name)) continue;
      const rotation = f.imageMediaMetadata?.rotation;
      const day = String(f.imageMediaMetadata?.time ?? '').slice(0, 10);
      if (!Number.isInteger(rotation) || !day) continue;
      if (!days.has(day)) days.set(day, []);
      days.get(day).push(f);
    }
    for (const photos of days.values()) {
      if (photos.length < TURN_SESSION) continue;
      const tally = new Map();
      for (const f of photos) tally.set(f.imageMediaMetadata.rotation, (tally.get(f.imageMediaMetadata.rotation) ?? 0) + 1);
      const [usual, n] = [...tally].sort((a, b) => b[1] - a[1])[0];
      if (n / photos.length < TURN_AGREES) continue;
      for (const f of photos) {
        const r = f.imageMediaMetadata.rotation;
        if (r !== usual) turned.push({ name: f.name, path: `${place.path}/${f.name}`, url: f.webViewLink, degrees: (((usual - r) % 4) + 4) % 4 * 90 });
      }
    }
  }

  // Each folder's changes beside its new rows (and the folders with changes only): to apply some, leave others.
  const filesIn = new Map();
  for (const item of items.values()) {
    if (!isFolder(item)) continue;
    const path = placeOf(item.id)?.path;
    if (path) filesIn.set(path, (children.get(item.id) || []).filter(f => !isFolder(f)).length);
  }
  const changedIn = new Map();
  for (const e of edits) {
    const c = changedIn.get(e.folder) ?? { changed: 0, kinds: {} };
    c.changed++;
    c.kinds[e.kind] = (c.kinds[e.kind] ?? 0) + 1;
    changedIn.set(e.folder, c);
  }
  for (const f of byFolder) {
    Object.assign(f, changedIn.get(f.folder) ?? { changed: 0, kinds: {} });
    changedIn.delete(f.folder);
  }
  for (const [folder, c] of [...changedIn].sort((a, b) => b[1].changed - a[1].changed))
    byFolder.push({ folder, new: 0, files: filesIn.get(folder) ?? null, ...c });

  return {
    edits,
    creates,
    display: [...display, ...edited],
    // What the reading knows of each file, for putting the folders in order (server/photo-files.mjs).
    index: { items, home, info, flags: checked.flags, folderPath: id => placeOf(id)?.path ?? null },
    unknown: unknown.slice(0, LOOKUPS),
    summary: {
      ...summary,
      newRows: creates.length,
      newFiles: added.length,
      newFolders,
      byFolder,
      sameName,
      leftOut,
      turned,
      wings: wingChecks.wingSide.count || wingChecks.wingTurned.count ? wingChecks : null,
      toDelete: [...toDelete.values()].map(t => ({ ...t, kb: Math.round(t.kb) })).sort((a, b) => b.files - a.files),
      names: checked.summary,
      notListed,
      setAside,
    },
  };
}

const dirOf = path => String(path ?? '').split('/').slice(0, -1).join('/');
/** A cell as the card says it: a size to a tenth, nothing as —. */
const shownValue = v => (v === null || v === undefined || v === '' ? '—' : typeof v === 'number' ? Math.round(v * 10) / 10 : v);
/** The camera's capture time as text ("2026-07-20 10:15"), or ''. */
const takenText = file => {
  const m = /(\d{4}):(\d{2}):(\d{2}) (\d{2}):(\d{2})/.exec(String(file.imageMediaMetadata?.time ?? ''));
  return m ? `${m[1]}-${m[2]}-${m[3]} ${m[4]}:${m[5]}` : '';
};
/** The camera's capture time as milliseconds (its own clock, read as UTC), or null. */
const takenMs = file => {
  const m = /(\d{4}):(\d{2}):(\d{2}) (\d{2}):(\d{2}):(\d{2})/.exec(String(file.imageMediaMetadata?.time ?? ''));
  return m ? Date.UTC(+m[1], m[2] - 1, +m[3], +m[4], +m[5], +m[6]) : null;
};

/** Cells compared as the sheet keeps them: numbers within a rounding, texts as they are, empty as empty. */
function same(field, before, after) {
  if (blank(before) && blank(after)) return true;
  if (typeof after === 'number' && typeof before === 'number')
    return field === 'Size KB' ? sameSize(before, after) : Math.abs(before - after) < 1e-6;
  return String(before ?? '') === String(after ?? '');
}

/** A photo name's ID as written, without separators and in capitals ("CAMO77986": its letter O is a zero); null without one. */
const writtenId = parsed =>
  parsed
    ? parsed.id
        .replace(/[\s_-]+/g, '')
        .toUpperCase()
        .replace(/^CAM[O\d]+$/, t => t.replace(/O/g, '0'))
    : null;
/** Two folders as the sheet writes them are one when a path ends in the other (rows written from a folder further down). */
const sameFolder = (a, b) => a === b || a.endsWith(`/${b}`) || b.endsWith(`/${a}`);

/** A day's renamed photos of a folder share one turn when at least this many, this share of them, agree. */
const TURN_SESSION = 5;
const TURN_AGREES = 0.8;
/** A session covers nearby IDs: one further than this from every photo around it is out of place (as the Rename Photos app). */
const SEQUENCE_GAP = 15;
/** Photos looked at before and after one, in the order they were taken. */
const AROUND = 3;
/** A folder is one country's when this share of its photos (and at least FOLDER_PHOTOS of them) are of butterflies from it. */
const FOLDER_SHARE = 0.7;
const FOLDER_PHOTOS = 20;

/**
 * The new photos against the workbook and the photos around them. `flags`: Map file ID → what to look at,
 * each { kind, … }; `summary`: the counts, with examples (each with the photo's `url` on Drive).
 *  - rename: Photo_dorsal and Photo_ventral look up <ID>d.JPG and <ID>v.JPG (capitals aside); this name
 *    is another way of writing it (`to`: the name they find).
 *  - unknownId: the ID is not in the workbook (`maybe`: when it is out of order too, workbook IDs one character
 *    away that fit the photos around it and have no such photo yet).
 *  - unnamed: not a specimen's name (the camera's).
 *  - outOfOrder: its ID is far from those of the photos taken just before and after it in its folder
 *    (`around`), which is how a misread ID looks.
 *  - otherFolder: photos of the same ID are in another listed folder too (`other`): another photo, so one of the
 *    two is misnamed or the ID was used on two butterflies; or the same photo filed twice (`copy`).
 *  - unpaired: the butterfly's other view is in no listed folder (`missing`).
 *  - beforeCollection: taken before the butterfly was collected or preserved (`days` before `date`), so the
 *    ID is another butterfly's.
 *  - otherCountry: the butterfly is from another country (`country`) than nearly all in its folder (`folder`).
 * `linked` counts the photos the sheets find as they are; `otherViews` the extra views and other formats
 * (.HEIC), which only the CRISPR sheet looks up. RAW files and other files are not checked.
 */
function checkPhotos({ added, info, views, where, place, photosIn, folderOf }) {
  const flags = new Map();
  const kinds = ['rename', 'unknownId', 'unnamed', 'outOfOrder', 'otherFolder', 'unpaired', 'beforeCollection', 'otherCountry'];
  const found = Object.fromEntries(kinds.map(k => [k, { count: 0, examples: [] }]));
  const out = { photos: 0, linked: 0, butterflies: 0, otherViews: 0 };
  if (!info.size) return { flags, summary: null };
  const flag = (file, kind, detail = {}) => {
    if (!flags.has(file.id)) flags.set(file.id, []);
    flags.get(file.id).push({ kind, ...detail });
    found[kind].count++;
    if (found[kind].examples.length < EXAMPLES) found[kind].examples.push({ name: file.name, in: folderOf(file), url: file.webViewLink, ...detail });
  };
  const read = file => {
    const parsed = specimenName(file.name);
    // The ID as written, and its number in its series.
    const written = writtenId(parsed);
    const number = written ? /^(\D*)(\d+)$/.exec(written) : null;
    return {
      file,
      parsed,
      id: parsed ? knownId(parsed.id, info) : null,
      written,
      series: number ? number[1] : null,
      n: number ? Number(number[2]) : null,
      t: takenMs(file),
    };
  };
  // A folder's photos in the order they were taken, and the country nearly all its butterflies are from.
  const folders = new Map();
  const folderInfo = folderId => {
    if (folders.has(folderId)) return folders.get(folderId);
    const photos = photosIn(folderId).map(read);
    const timed = photos.filter(x => x.t !== null && x.n !== null).sort((a, b) => a.t - b.t || a.file.name.localeCompare(b.file.name));
    const countries = new Map();
    let known = 0;
    for (const x of photos) {
      const country = x.id ? info.get(x.id)?.country : null;
      if (!country) continue;
      known++;
      countries.set(country, (countries.get(country) || 0) + 1);
    }
    const [top, n] = [...countries].sort((a, b) => b[1] - a[1])[0] ?? [null, 0];
    const about = { timed, at: new Map(timed.map((x, i) => [x.file.id, i])), country: known >= FOLDER_PHOTOS && n / known >= FOLDER_SHARE ? top : null };
    folders.set(folderId, about);
    return about;
  };
  // Workbook IDs without a photo of a view, by length (an unknown ID is compared with those one character away).
  let lacking = null;
  const oneAway = (written, view, fits) => {
    lacking ??= [...info.keys()];
    const near = [];
    for (const id of lacking) {
      if (id.length !== written.length || views.has(`${id}|${view}`)) continue;
      let differ = 0;
      for (let i = 0; i < id.length && differ < 2; i++) if (id[i] !== written[i]) differ++;
      if (differ === 1 && fits(Number(/(\d+)$/.exec(id)?.[1]))) near.push(id);
      if (near.length === 3) break;
    }
    return near;
  };

  const linked = new Set();
  for (const file of added) {
    if (!PHOTO.test(file.name) || RAW.test(file.name)) continue;
    out.photos++;
    const x = read(file);
    if (!x.parsed) {
      flag(file, 'unnamed');
      continue;
    }
    const about = folderInfo(file.parent);
    const at = about.at.get(file.id);
    // The photos of other butterflies of its series taken just before and after it.
    const near =
      at === undefined
        ? []
        : [...about.timed.slice(Math.max(0, at - AROUND), at), ...about.timed.slice(at + 1, at + 1 + AROUND)].filter(
            y => y.written !== x.written && y.series === x.series,
          );
    const fits = n => near.some(y => Math.abs(y.n - n) <= SEQUENCE_GAP);
    const outOfOrder = near.length > 0 && !fits(x.n);
    if (outOfOrder) {
      const before = about.timed.slice(0, at).findLast(y => y.written !== x.written);
      const after = about.timed.slice(at + 1).find(y => y.written !== x.written);
      flag(file, 'outOfOrder', { around: [before?.written, after?.written].filter(Boolean) });
    }
    // The same ID on photos of another folder: the same photo filed twice (`copy`), or another photo.
    const here = place(file);
    const others = (where.get(x.written) ?? []).filter(o => !sameFolder(o.folder, here.folder));
    if (others.length) {
      const copy = others.find(o => sameSize(o.size, here.size) && same('Capture Date', o.capture, here.capture));
      flag(file, 'otherFolder', { other: (copy ?? others[0]).folder, ...(copy ? { copy: true } : {}) });
    }
    if (!x.id) {
      // Out of order too: a workbook ID one character away that fits the photos around it is likely the one meant.
      const maybe = outOfOrder ? oneAway(x.written, x.parsed.view, fits) : [];
      flag(file, 'unknownId', maybe.length ? { maybe } : {});
      continue;
    }
    // A .jpeg takes the .JPG the lookups expect; another format keeps its own.
    const jpeg = /^jpe?g$/i.test(x.parsed.ext);
    const right = rightName(file.name, info);
    const exact = right === file.name;
    if (!exact) flag(file, 'rename', { to: right });
    else if (x.parsed.extra || !jpeg) out.otherViews++;
    else {
      out.linked++;
      linked.add(x.id);
    }
    if (!x.parsed.extra && !views.has(`${x.id}|${x.parsed.view === 'd' ? 'v' : 'd'}`))
      flag(file, 'unpaired', { missing: x.parsed.view === 'd' ? 'ventral' : 'dorsal' });
    const specimen = info.get(x.id) ?? {};
    if (x.t !== null && typeof specimen.date === 'number') {
      const day = Math.floor((x.t - SHEETS_EPOCH) / 86_400_000);
      if (day < Math.floor(specimen.date)) flag(file, 'beforeCollection', { days: Math.floor(specimen.date) - day, date: isoDay(specimen.date) });
    }
    if (about.country && specimen.country && specimen.country !== about.country)
      flag(file, 'otherCountry', { country: specimen.country, folder: about.country });
  }
  out.butterflies = linked.size;
  return { flags, summary: { ...out, ...found } };
}
const isoDay = serial => new Date(SHEETS_EPOCH + Math.floor(serial) * 86_400_000).toISOString().slice(0, 10);

/**
 * The specimens photos are named after: Map ID (in capitals) → { date, country }, from the CAM_ID
 * columns of the sheets that show photos. `date`: the earliest day the butterfly could be photographed
 * (collected in the field; preserved, dead or brought in at the insectary); `country`: where it was collected.
 */
export function specimens(store) {
  // Kept until the three sheets change (asked in a few milliseconds; reading them takes half a second).
  const key = JSON.stringify(
    store.db
      .prepare(
        "SELECT count(*) n, max(updated_at) at, sum(version) v, sum(missing) m, sum(observed) o FROM records WHERE sheet IN ('Collection_data', 'Insectary_data', 'CRISPR')",
      )
      .get(),
  );
  const kept = specimensKept.get(store.db);
  if (kept?.key === key) return kept.out;
  const out = new Map();
  const text = v => String(v ?? '').trim();
  // Only the cells used, picked by SQLite (parsing every row of three sheets took half a second).
  const read = (sheet, field, dates, country = null) => {
    const picked = [field, ...dates, ...(country ? [country] : [])];
    const sql = `SELECT ${picked.map((f, i) => `json_extract(values_json, '$."${f}"') AS c${i}`).join(', ')} FROM records WHERE sheet=? AND missing=0 AND observed=1`;
    for (const r of store.db.prepare(sql).all(sheet)) {
      const values = Object.fromEntries(picked.map((f, i) => [f, r[`c${i}`]]));
      const id = text(values[field]).toUpperCase();
      if (!id || /^(NA|N\/A|NOT GIVEN|TO BE ASSIGNED)$/.test(id)) continue;
      const entry = out.get(id) ?? out.set(id, {}).get(id);
      const date = dates.map(f => values[f]).find(v => typeof v === 'number');
      if (date !== undefined && !(entry.date <= date)) entry.date = date;
      const where = country ? text(values[country]) : '';
      if (where && !/^(NA|NOT_FOUND|NOT_PROVIDED)$/i.test(where)) entry.country ??= where;
    }
  };
  read('Collection_data', 'CAM_ID', ['Collection_date'], 'Country');
  read('Collection_data', 'CAM_ID_insectary', ['Collection_date'], 'Country');
  read('Insectary_data', 'CAM_ID', ['Preservation_date', 'Death_date', 'Intro2Insectary_date']);
  read('CRISPR', 'CAM_ID', []);
  specimensKept.set(store.db, { key, out });
  return out;
}
const specimensKept = new WeakMap();

/**
 * The Photo_links folders holding photos named after `ids`, and what the other butterflies of those
 * folders are: Map ID (in capitals) → [{ folder, taken (its photos' earliest Capture Date, a serial),
 * country, year }]. `country` and `year`: what nearly all the folder's butterflies the workbook knows
 * share (as checkPhotos tells a folder's country), { value, n, of }, else null. `except`: IDs left out
 * of those counts (the rows being renamed). An ID without photos is not in the map.
 */
export function photoFoldersOf(store, ids, { except = [] } = {}) {
  const wanted = new Set([...ids].map(id => String(id).trim().toUpperCase()));
  const out = new Map();
  if (!wanted.size) return out;
  const info = specimens(store);
  const left = new Set([...except].map(id => String(id).trim().toUpperCase()));
  const rows = store.db
    .prepare(
      `SELECT json_extract(values_json, '$."Full Path"') path, json_extract(values_json, '$.Name') name, json_extract(values_json, '$."Capture Date"') taken
       FROM records WHERE sheet = ? AND missing = 0 AND observed = 1 AND json_extract(values_json, '$.Type') = 'File'`,
    )
    .all(SHEET);
  const folders = new Map();
  const found = new Map();
  for (const r of rows) {
    if (!PHOTO.test(r.name ?? '') && !RAW.test(r.name ?? '')) continue;
    const id = specimenName(r.name)?.id?.toUpperCase();
    if (!id) continue;
    const folder = String(r.path ?? '').split('/').slice(0, -1).join('/');
    if (wanted.has(id)) {
      const places = found.get(id) ?? found.set(id, new Map()).get(id);
      const taken = typeof r.taken === 'number' ? r.taken : null;
      const was = places.get(folder);
      places.set(folder, was === undefined || was === null || (taken !== null && taken < was) ? taken : was);
    }
    const known = left.has(id) || wanted.has(id) ? null : info.get(id);
    if (!known) continue;
    const f = folders.get(folder) ?? folders.set(folder, { ids: new Set(), countries: new Map(), years: new Map() }).get(folder);
    if (f.ids.has(id)) continue;
    f.ids.add(id);
    if (known.country) f.countries.set(known.country, (f.countries.get(known.country) ?? 0) + 1);
    if (typeof known.date === 'number') {
      const year = new Date(SHEETS_EPOCH + Math.floor(known.date) * 86_400_000).getUTCFullYear();
      f.years.set(year, (f.years.get(year) ?? 0) + 1);
    }
  }
  const most = counts => {
    const of = [...counts.values()].reduce((a, b) => a + b, 0);
    const [value, n] = [...counts].sort((a, b) => b[1] - a[1])[0] ?? [null, 0];
    return of >= FOLDER_PHOTOS && n / of >= FOLDER_SHARE ? { value, n, of } : null;
  };
  for (const [id, places] of found)
    out.set(
      id,
      [...places].map(([folder, taken]) => {
        const f = folders.get(folder);
        return { folder, taken, country: f ? most(f.countries) : null, year: f ? most(f.years) : null };
      }),
    );
  return out;
}

/** The sheet's rows as planPhotoLinks takes them. */
export function photoLinkRows(store) {
  return store.db
    .prepare('SELECT id, row_num, values_json FROM records WHERE sheet=? AND missing=0 AND observed=1 AND row_num>1 ORDER BY row_num')
    .all(SHEET)
    .map(r => ({ id: r.id, row: r.row_num, values: JSON.parse(r.values_json) }));
}

/** A folder named by its Drive ID or link. */
const folderIdIn = text => driveIdOf(text) ?? (/^[\w-]{20,}$/.test(String(text).trim()) ? String(text).trim() : null);

/** The path of an item from `home`, by the names of its folders. */
export const pathFrom = (items, home) => item => {
  const parts = [];
  for (let f = item; f && f.id !== home; f = f.parent ? items.get(f.parent) : null) parts.unshift(f.name);
  return parts.join('/');
};

/** The folders named in `texts` (a Drive link or ID, a path from `home`, or a name no other folder has): { ids, notFound }. */
function namedFolders(texts, items, home) {
  const ids = [];
  const notFound = [];
  const folders = [...items.values()].filter(f => f.mimeType === FOLDER && f.id !== home);
  const pathFromHome = pathFrom(items, home);
  for (const text of texts) {
    // A link or an ID (a long name without spaces looks like one: it is then looked for by name).
    const linked = folderIdIn(text);
    if (linked && items.get(linked)?.mimeType === FOLDER) {
      ids.push(linked);
      continue;
    }
    const wanted = lower(String(text).trim().replace(/^\/+|\/+$/g, ''));
    const byPath = folders.filter(f => lower(pathFromHome(f)) === wanted || lower(pathFromHome(f)).endsWith(`/${wanted}`));
    const named = byPath.length ? byPath : folders.filter(f => lower(f.name) === wanted);
    if (named.length === 1) ids.push(named[0].id);
    else notFound.push(text);
  }
  return { ids, notFound };
}

/**
 * Reads the photo folders and compares them with the sheet: planPhotoLinks' answer plus
 * `read` { folders, files, requests, seconds, rows }.
 *  - add: folders to start listing, each a name or path among those the last reading offered
 *    (`notListed`), or a Drive link or ID.
 *  - only: the folders to bring up to date (with what they hold), named the same way. Only their
 *    files are read (the folders' names of the rest, to place them), and the rest of the sheet is left as it is.
 */
export async function scanPhotoLinks({ store, drive, add = [], only = [], timeZone = 'Europe/London' }) {
  const started = Date.now();
  const rows = photoLinkRows(store);
  const rootIds = rows
    .filter(r => r.values.Type === 'Folder' && !String(r.values['Full Path'] ?? '').includes('/'))
    .map(r => driveIdOf(r.values.URL))
    .filter(Boolean);
  // The folder that holds the listed folders: the parent most of them share.
  const parents = new Map();
  for (const meta of await Promise.all(rootIds.map(id => drive.get(id)))) {
    const parent = meta && !meta.gone ? meta.parents?.[0] : null;
    if (parent && !rootIds.includes(parent)) parents.set(parent, (parents.get(parent) || 0) + 1);
  }
  const home = [...parents].sort((a, b) => b[1] - a[1])[0]?.[0] ?? null;
  const tops = [...(home ? [home] : []), ...rootIds, ...[...add, ...only].map(folderIdIn).filter(Boolean)];
  const items = await driveTree(drive, tops, { foldersOnly: only.length > 0 });
  const added = namedFolders(add, items, home);
  const chosen = namedFolders(only, items, home);

  // Only some folders: they and the folders inside them, with their files.
  let scope = null;
  if (only.length) {
    scope = new Set(chosen.ids);
    for (const item of items.values()) if (item.mimeType === FOLDER && item.parent && scope.has(item.parent)) scope.add(item.id);
    const queue = [...scope];
    await Promise.all(
      Array.from({ length: 8 }, async () => {
        while (queue.length) {
          const folderId = queue.shift();
          for (const item of await drive.children(folderId)) if (!items.has(item.id)) items.set(item.id, { ...item, parent: folderId });
        }
      }),
    );
  }

  const input = { rows, items, home, add: added.ids, scope, ids: specimens(store), timeZone, wings: wingSides(store) };
  let plan = planPhotoLinks(input);
  if (plan.unknown.length) {
    const lookups = new Map();
    const queue = [...plan.unknown];
    await Promise.all(
      Array.from({ length: 8 }, async () => {
        while (queue.length) {
          const id = queue.shift();
          lookups.set(id, await drive.get(id).catch(() => null));
        }
      }),
    );
    plan = planPhotoLinks({ ...input, lookups });
  }
  const all = [...items.values()];
  return {
    ...plan,
    notFound: [...added.notFound, ...chosen.notFound],
    only: scope ? chosen.ids.map(id => items.get(id).name) : null,
    read: {
      folders: all.filter(isFolder).length,
      files: all.length - all.filter(isFolder).length,
      requests: drive.requests ?? null,
      seconds: Math.round((Date.now() - started) / 100) / 10,
      rows: rows.length,
    },
  };
}
