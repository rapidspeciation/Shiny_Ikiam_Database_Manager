// A worker thread of the assistant (server/assistant-host.mjs starts it): the AI's work runs here,
// so a long tool call never keeps the app from answering people. It reads the app's database on its
// own connection (server/store-reader.mjs) and writes only what its role may:
// - 'tools': the assistant's MCP tool calls (all but those the app keeps, MAIN_TOOLS); it writes
//   its proposals and their conversations, and tells the app whose proposals changed.
// - 'views': the proposals as Cambios propuestos shows them (read-only).
// Nothing here reaches Google: applying a proposal, the outbox and the syncs stay with the app.
import { MessageChannel, parentPort, workerData } from 'node:worker_threads';
import { PROPOSAL_TABLES, createStoreReader } from './store-reader.mjs';
import { createAssistant } from './assistant.mjs';
import { sharedChecks } from './checks-host.mjs';
import { cachedRows } from './records-tool.mjs';

const { role, path, localMode, spreadsheetId, layouts, google, config } = workerData;
export const store = createStoreReader({
  path,
  writable: role === 'tools' ? PROPOSAL_TABLES : [],
  localMode,
  spreadsheetId,
  layouts,
  google,
  config,
});
// The checks' scan, the suggested edits and the alerts: the app's own results, asked for over a port of their own.
const { port1, port2 } = new MessageChannel();
sharedChecks(port1, store);
parentPort.postMessage({ type: 'checks', port: port2 }, [port2]);
const assistant = createAssistant({
  store,
  config,
  role,
  onChanged: (ownerId, page) => parentPort.postMessage({ type: 'changed', ownerId, page }),
});

async function answer(m) {
  if (m.type === 'mcp' && role === 'tools') return assistant.mcp(m.headers ?? {}, m.body);
  if (m.type === 'views' && role === 'views')
    return assistant.listedViews(m.rows, new Map(m.titles ?? []), new Set(m.have ?? []), m.full ? new Set(m.full) : null);
  if (m.type === 'curation' && role === 'tools') return assistant.curation[m.what](...m.args);
  // A chat opened: started before its first call, then the sheet most calls read, parsed once this is answered.
  if (m.type === 'warm' && role === 'tools') {
    setImmediate(() => {
      try {
        cachedRows(store, 'Collection_data');
      } catch (e) {
        console.error('Tools worker warm-up:', e.message);
      }
    });
    return true;
  }
  throw new Error(`The ${role} worker does not answer ${m.type}`);
}

parentPort.on('message', m => {
  if (m?.type === 'layouts') return store.setLayouts(m.layouts);
  if (m?.type === 'google') return store.setGoogle(m.state);
  if (m?.id === undefined) return;
  answer(m).then(
    out => {
      try {
        parentPort.postMessage({ type: 'reply', id: m.id, out });
      } catch (e) {
        parentPort.postMessage({ type: 'reply', id: m.id, error: { message: e.message, code: 'NOT_SENT' } });
      }
    },
    e => parentPort.postMessage({ type: 'reply', id: m.id, error: { message: e.message, code: e.code ?? null } }),
  );
});
