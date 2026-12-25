import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtempSync, mkdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { Store } from '../server/store.mjs';
import { LocalSheets } from '../server/sheets.mjs';
import { parseDateText } from '../server/schema.mjs';
import { createAssistant } from '../server/assistant.mjs';
import { createApp } from '../server/index.mjs';
import { setPasswordHashCost } from '../server/auth.mjs';
import { signIn, until } from './helpers/assistant.mjs';

setPasswordHashCost(16);

// Links to a proposal (its own page #/propuestas/<id>; beside its chat #/asistente?propuesta=…&chat=…), and the live list of
// Cambios propuestos sending nothing again when nothing changed but the page's own edits.

const SEED = {
  Insectary_stocks: [
    { row: 2, values: { 'CLUTCH NUMBER': 900, SPECIES: 'Mechanitis lysimnia', 'HATCHING DATE': parseDateText('2026-09-05') } },
    { row: 3, values: { 'CLUTCH NUMBER': 901, SPECIES: 'Mechanitis lysimnia', 'INSECTARY OR LABORATORY': 'Insectary' } },
  ],
  Collection_data: [{ row: 2, values: { Collector: 'FCH - Franz Chandi', SPECIES: 'Oleria onega' } }],
};
const THREAD = '5c8de89d-bbaf-4328-b354-74733e099781';

async function setup(config = {}) {
  const store = new Store({ localMode: true }, { sheets: new LocalSheets(SEED) });
  await store.sync({ sheets: Object.keys(SEED) });
  const assistant = createAssistant({ store, config: { chatMoveDelayMs: 5, ...config } });
  const { call, http } = signIn(store, assistant, { id: 'u-franz', displayName: 'Franz Chandi' });
  const stock = row => store.getRecordBySheetRow('Insectary_stocks', row);
  return { store, call, http, stock };
}

test('proposal results carry a link to the proposal on its own page, and one beside its chat', async () => {
  const { store, call, stock } = await setup({ publicUrl: 'https://ithomiini-ikiam.com/' });
  const own = id => `https://ithomiini-ikiam.com/#/propuestas/${id}`;
  try {
    const made = await call('propose_changes', {
      reason: 'Insectario',
      changes: [{ recordId: stock(2).id, values: { 'INSECTARY OR LABORATORY': 'Laboratory' } }],
    });
    assert.equal(made.link, own(made.proposalId));
    assert.equal(made.assistantLink, `https://ithomiini-ikiam.com/#/asistente?propuesta=${made.proposalId}`);
    // Once the proposal is known to be a T3 chat's, the Asistente link names the chat too; its own page stays.
    store.db.prepare('UPDATE ai_proposals SET t3_thread = ? WHERE id = ?').run(THREAD, made.proposalId);
    const chatLink = `https://ithomiini-ikiam.com/#/asistente?propuesta=${made.proposalId}&chat=${THREAD}`;
    const read = await call('get_proposal', { proposalId: made.proposalId });
    assert.deepEqual([read.link, read.assistantLink], [own(made.proposalId), chatLink]);
    const revised = await call('update_proposal', { proposalId: made.proposalId, rows: [{ index: 0, values: { NOTES: 'ok' } }] });
    assert.deepEqual([revised.link, revised.assistantLink], [own(made.proposalId), chatLink], JSON.stringify(revised));
    // A notebook page matched: its proposal's links; matched again in place: the same proposal and chat.
    const page = {
      kind: 'stocks',
      year: 2026,
      lines: [{ raw: '901 larvas sanas', values: { 'CLUTCH NUMBER': '901', NOTES: 'larvas sanas' } }],
    };
    const matched = await call('match_notebook', page);
    assert.equal(matched.link, own(matched.proposalId), JSON.stringify(matched));
    store.db.prepare('UPDATE ai_proposals SET t3_thread = ? WHERE id = ?').run(THREAD, matched.proposalId);
    const again = await call('match_notebook', { ...page, replaceProposalId: matched.proposalId });
    assert.equal(again.link, own(matched.proposalId));
    assert.equal(again.assistantLink, `https://ithomiini-ikiam.com/#/asistente?propuesta=${matched.proposalId}&chat=${THREAD}`);
    // Without a known chat: every chat's pending proposals, each with its links.
    const listed = await call('list_proposals', {});
    assert.equal(listed.chatLink, undefined);
    assert.deepEqual(
      listed.proposals.map(p => [p.proposalId, p.status, p.link]).sort(),
      [made, matched].map(p => [p.proposalId, 'pending', own(p.proposalId)]).sort(),
    );
  } finally {
    store.close?.();
  }
  // Without the app's address: the links within the app.
  const plain = await setup();
  const made = await plain.call('propose_changes', {
    reason: 'x',
    changes: [{ recordId: plain.stock(3).id, values: { 'INSECTARY OR LABORATORY': 'Laboratory' } }],
  });
  assert.equal(made.link, `#/propuestas/${made.proposalId}`);
  assert.equal(made.assistantLink, `#/asistente?propuesta=${made.proposalId}`);
  plain.store.close?.();
});

test("list_proposals from a T3 chat: that chat's proposals, pending and reviewed, and the page with them all", async () => {
  const OTHER = '0f1e2d3c-4b5a-4968-8776-655443322110';
  let calling = THREAD;
  // T3 Code's chats as the assistant reads them: the calls come from `calling`.
  const t3Chats = {
    available: true,
    threads: ids => new Map(ids.map(id => [id, { title: 'Cuaderno' }])),
    threadOfToolUse: () => calling,
    onlyRunning: () => calling,
    open: () => null,
    chatsOf: () => [],
    findProposals: async () => new Map(),
  };
  const { store, call, http, stock } = await setup({ publicUrl: 'https://ithomiini-ikiam.com', t3Chats });
  try {
    const first = await call('propose_changes', { reason: 'a', changes: [{ recordId: stock(2).id, values: { NOTES: 'uno' } }] });
    const second = await call('propose_changes', { reason: 'b', changes: [{ recordId: stock(3).id, values: { NOTES: 'dos' } }] });
    calling = OTHER;
    const elsewhere = await call('propose_changes', { reason: 'c', changes: [{ recordId: stock(2).id, values: { NOTES: 'tres' } }] });
    assert.equal((await http('POST', `/api/chat/proposals/${first.proposalId}/discard`)).status, 200);
    calling = THREAD;
    const listed = await call('list_proposals', {});
    assert.equal(listed.chat, THREAD);
    assert.equal(listed.chatLink, `https://ithomiini-ikiam.com/#/propuestas?chat=${THREAD}`);
    assert.deepEqual(
      listed.proposals.map(p => [p.proposalId, p.status, p.rows, p.link]),
      [
        [second.proposalId, 'pending', 1, `https://ithomiini-ikiam.com/#/propuestas/${second.proposalId}`],
        [first.proposalId, 'discarded', 1, `https://ithomiini-ikiam.com/#/propuestas/${first.proposalId}`],
      ],
    );
    const all = await call('list_proposals', { allChats: true });
    assert.deepEqual(all.proposals.map(p => p.proposalId).sort(), [second.proposalId, elsewhere.proposalId].sort());

    // A page this chat left pending, read again from another chat: it moves there, with its id, out of this one.
    const page = { kind: 'stocks', year: 2026, lines: [{ raw: '902 larvas sanas', values: { 'CLUTCH NUMBER': '902', NOTES: 'larvas sanas' } }] };
    const left = await call('match_notebook', page);
    assert.ok(left.proposalId, JSON.stringify(left));
    calling = OTHER;
    const gathered = await call('match_notebook', { ...page, replaceProposalId: left.proposalId });
    assert.equal(gathered.proposalId, left.proposalId);
    assert.ok((await call('list_proposals', {})).proposals.some(p => p.proposalId === left.proposalId), 'in the chat that read it again');
    calling = THREAD;
    assert.ok(!(await call('list_proposals', {})).proposals.some(p => p.proposalId === left.proposalId), 'no longer in the old one');

    // T3 has not recorded the call yet when it runs: the page moves a moment later.
    const late = await call('match_notebook', { ...page, lines: [{ raw: '903 larvas', values: { 'CLUTCH NUMBER': '903', NOTES: 'larvas' } }] });
    calling = null;
    await call('match_notebook', { ...page, lines: [{ raw: '903 larvas', values: { 'CLUTCH NUMBER': '903', NOTES: 'larvas' } }], replaceProposalId: late.proposalId }, { 'claudecode/toolUseId': 'toolu_late' });
    calling = OTHER;
    await until(() => store.db.prepare('SELECT t3_thread FROM ai_proposals WHERE id = ?').get(late.proposalId).t3_thread === OTHER);
    calling = THREAD;
  } finally {
    store.close?.();
  }
});

test('the live list: "unchanged" when nothing changed but this page\'s own edits', async () => {
  const { call, http, stock } = await setup({ proposalWaitMs: 60 });
  const made = await call('propose_changes', {
    reason: 'Insectario',
    changes: [{ recordId: stock(2).id, values: { 'INSECTARY OR LABORATORY': 'Laboratory' } }],
  });
  const list = (page, query = {}) => http('GET', '/api/chat/proposals', { page, query: { all: '1', chat: 'all', ...query } });
  // The first request: the whole list, tagged (a reload with nothing new is a 304), with its stamp.
  const first = await list('A');
  assert.equal(first.tagged, true);
  assert.ok(first.body.revision && first.body.stamp);
  assert.equal(first.body.proposals.length, 1);
  const held = { wait: '1', revision: first.body.revision, stamp: first.body.stamp };
  // Nothing changed: the long poll ends with only that.
  const quiet = await list('A', held);
  assert.deepEqual(quiet.body, { unchanged: true, revision: first.body.revision, stamp: first.body.stamp });
  assert.ok(!quiet.tagged);
  // Another stamp (the page shows other chats or titles): the whole list.
  assert.equal((await list('A', { ...held, stamp: 'other' })).body.proposals.length, 1);

  // Page A edits a cell: A's waiting request is not woken, B's is (with the whole list).
  let doneA = false;
  const waitA = list('A', held).then(out => ((doneA = true), out));
  const waitB = list('B', held);
  const edit = await http('POST', `/api/chat/proposals/${made.proposalId}/edit`, {
    page: 'A',
    body: { cells: [{ key: stock(2).id, field: 'NOTES', value: 'larvas sanas' }] },
  });
  assert.equal(edit.status, 200, JSON.stringify(edit.body));
  const outB = await waitB;
  assert.equal(outB.body.proposals.length, 1);
  assert.notEqual(outB.body.revision, first.body.revision);
  assert.equal(doneA, false, "A's own edit does not wake A");
  const outA = await waitA;
  assert.deepEqual(outA.body, { unchanged: true, revision: outB.body.revision, stamp: first.body.stamp });
  // A page that held the list before the edit, asking now: A has it already, B does not.
  assert.equal((await list('A', held)).body.unchanged, true);
  assert.equal((await list('B', held)).body.proposals.length, 1);
  // Anyone else's change after A's edit: the whole list for A too.
  await call('update_proposal', { proposalId: made.proposalId, rows: [{ index: 0, values: { 'INSECTARY OR LABORATORY': 'Insectary' } }] });
  assert.equal((await list('A', held)).body.proposals.length, 1);
});

test('the app: T3 status names its environment, clean SPA routes serve index.html with base', async () => {
  const home = mkdtempSync(join(tmpdir(), 'ithomiini-t3-'));
  mkdirSync(join(home, 'userdata'));
  mkdirSync(join(home, 'web'));
  writeFileSync(join(home, 'web', 'index.html'), '<!doctype html><html><head><script src="./theme-boot.js"></script></head><body></body></html>');
  const ENV = '4e6c4765-8cfa-4adc-b761-3c3bae2ae7e0';
  writeFileSync(join(home, 'userdata', 'environment-id'), `${ENV}\n`);
  const store = new Store({ localMode: true }, { sheets: new LocalSheets(SEED) });
  await store.sync({ sheets: Object.keys(SEED) });
  const app = await createApp(
    {
      localMode: true,
      secureCookies: false,
      setupToken: 'test-setup-secret',
      syncIntervalMs: 0,
      webRoot: join(home, 'web'),
      t3: { url: 'https://t3.example.org', local: 'http://127.0.0.1:9', home },
    },
    { store, skipInitialSync: true },
  );
  const address = await app.listen(0, '127.0.0.1');
  try {
    const api = `http://127.0.0.1:${address.port}/ithomiini/api`;
    const setupAnswer = await fetch(`${api}/auth/setup`, {
      method: 'POST',
      headers: { 'content-type': 'application/json' },
      body: JSON.stringify({ token: 'test-setup-secret', username: 'testadmin', password: 'test12', displayName: 'Test' }),
    });
    const cookie = setupAnswer.headers.get('set-cookie').split(';')[0];
    assert.deepEqual(await (await fetch(`${api}/t3/status`, { headers: { cookie } })).json(), {
      url: 'https://t3.example.org',
      environmentId: ENV,
      // T3 has no state here (no projects): no own project to open on.
      projectKey: null,
      chat: null,
      // Nor does it answer (port 9): its version is not known.
      version: null,
    });
    // Clean history routes serve the SPA shell directly with <base href="/ithomiini/" />; base without slash redirects.
    const site = `http://127.0.0.1:${address.port}`;
    const to = async url => {
      const out = await fetch(`${site}${url}`, { redirect: 'manual' });
      return [out.status, out.headers.get('location'), await out.text()];
    };
    const deep = await to(`/ithomiini/propuestas/${THREAD}`);
    assert.equal(deep[0], 200);
    assert.ok(deep[2].includes('<base href="/ithomiini/" />'));
    const byChat = await to(`/ithomiini/propuestas?chat=${THREAD}`);
    assert.equal(byChat[0], 200);
    assert.ok(byChat[2].includes('<base href="/ithomiini/" />'));
    const bare = await to('/ithomiini');
    assert.deepEqual(bare.slice(0, 2), [302, '/ithomiini/']);
    assert.equal((await to('/ithomiini/propuestas/assets/index-abc.js'))[0], 404);
  } finally {
    await app.close();
    rmSync(home, { recursive: true, force: true });
  }
});

test('the live list, lean: whole only the first two cards and those the page has rows of; one alone always whole', async () => {
  const { store, call, http, stock } = await setup();
  try {
    const propose = (row, values) => call('propose_changes', { reason: `fila ${row}`, changes: [{ recordId: stock(row).id, values }] });
    const third = await call('propose_changes', { reason: 'nueva', newRows: [{ sheet: 'Insectary_stocks', values: { 'CLUTCH NUMBER': 950, SPECIES: 'Mechanitis lysimnia' } }] });
    const second = await propose(3, { NOTES: 'dos' });
    const first = await propose(2, { NOTES: 'uno' });
    const list = async (query = {}) => (await http('GET', '/api/chat/proposals', { query: { all: '1', chat: 'all', ...query } })).body.proposals;
    const byId = proposals => Object.fromEntries(proposals.map(p => [p.proposalId ?? p.id, p]));
    // A page that does not ask for it gets everything, as before.
    assert.ok((await list()).every(p => p.changes.length === 1 && !p.lean));
    const lean = byId(await list({ lean: '1' }));
    // In the sheet's order: rows 2 and 3 first, the one with only a new row after them.
    assert.ok(lean[first.proposalId].changes[0].rowValues && lean[second.proposalId].changes[0].rowValues);
    const head = lean[third.proposalId];
    assert.deepEqual([head.changes, head.status, head.reason, head.revision], [[], 'pending', 'nueva', 1]);
    assert.deepEqual(head.lean, { rows: 1, sheet: 'Insectary_stocks' });
    // Its rows on their own, or in the list once the page has them.
    const [alone] = await list({ lean: '1', only: third.proposalId });
    assert.deepEqual([alone.changes.length, alone.lean], [1, undefined]);
    assert.deepEqual(byId(await list({ lean: '1', rows: third.proposalId }))[third.proposalId], alone);
    // What the page holds is not sent again, a head neither, until it changes.
    const have = Object.values(lean).map(p => p.digest).join(',');
    assert.ok((await list({ lean: '1', have })).every(p => p.same && !p.changes));
    await call('update_proposal', { proposalId: third.proposalId, reason: 'nueva, corregida' });
    const after = await list({ lean: '1', have });
    assert.deepEqual(after.filter(p => !p.same).map(p => [p.id, p.reason, p.lean.rows]), [[third.proposalId, 'nueva, corregida', 1]]);
  } finally {
    store.close?.();
  }
});
