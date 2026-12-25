// The assistant as the app runs it: what people use, and everything that reaches Google, in the
// app's own thread; the AI's work in worker threads (server/assistant-worker.mjs), so a long tool
// call or a big proposal's table never keeps the app from answering people.
// - The tools' workers (a few: server/worker-slot.mjs workerPool) answer T3 Code's tool calls (MCP tools/call), all but MAIN_TOOLS: those
//   write to Google or the app's state (apply, undo, the Wikiloc queue, the documents' sync, invitations), or
//   run apart already (`query`, a child process).
// - The views' worker builds the proposals as Cambios propuestos shows them (the list the page
//   asks for, and the answer to a person's edit in the table).
// The workers start with the first call that needs them. A call that takes longer than callMs
// is answered "call again" and its worker is replaced; a worker that fails three times in a
// minute is left aside (`degraded`: the work runs in the app's thread, as before), shown on /health
// (server/worker-slot.mjs).
// No worker (the work in the app's thread): an in-memory database (tests), ASSISTANT_WORKER=0, or
// a configuration that cannot be handed to a thread.
import { createAssistant } from './assistant.mjs';
import { serveChecks } from './checks-host.mjs';
import { layoutsFeed, workerMode, workerPool, workerSlot } from './worker-slot.mjs';

/** Tools that run in the app's thread. */
export const MAIN_TOOLS = new Set([
  'apply_proposal',
  'undo_edits',
  'preview_undo',
  'find_walk',
  'queue_walk',
  'sync_documents',
  'query',
  // They send email and write the invitations (server/invite-tool.mjs).
  'invite_person',
  'list_invitations',
  // It reads Google Drive and writes Photo_links (server/photo-links-tool.mjs).
  'sync_photo_links',
  // It changes files on Google Drive, then writes Photo_links.
  'organize_photos',
  // It asks Google for the project account's space.
  'drive_space',
  // They reach the person's «Fotos» tab, which talks to the app's thread (server/rename-photos.mjs).
  'rename_photos_read',
  'rename_photos_look',
  'rename_photos_edit',
  // It starts runs on GitHub and follows them for a minute and a half (server/site-updates.mjs).
  'update_websites',
  // They download photos from Drive, run the reader and keep the batches (server/drive-photos.mjs).
  'drive_photos',
  'drive_photos_look',
  'photo_files_look',
  'drive_photos_edit',
  // One identifier process for the app (server/identifier.mjs: 2.3 GB while loaded); this thread only waits on its pipe.
  'identify_species',
  // Its collection pictures come from Drive's copies kept by server/drive-photos.mjs.
  'reference_photos',
  // It shows a card of photos (server/photo-gallery.mjs).
  'show_photos',
  // The meeting document proposals live in the app's thread (server/meeting-doc.mjs).
  'meeting_doc_context',
  'meeting_doc_propose',
  'meeting_doc_get',
  'meeting_doc_apply',
  'meeting_doc_picture',
  // The instructions' comments and changes (server/doc-review.mjs) are kept by the app's thread.
  'doc_threads',
  'reply_doc_thread',
  'propose_doc_change',
  'revise_doc_change',
]);
const CALL_MS = 180_000;
const VIEWS_MS = 60_000;

/**
 * The assistant (server/assistant.mjs) with its tool calls and proposal views in workers where it
 * can: the same answers as createAssistant, plus status() for /health and inFlight() (tool calls
 * running in the worker, which a restart waits for). `checks`: the Revisión worker (createChecksHost), whose
 * scan the workers read instead of making their own. `workerUrl`, `callMs`, `viewsMs`, `backoffMs`: for tests.
 */
export function createAssistantHost({
  store,
  config = {},
  invitations = null,
  docReview = null,
  checks = null,
  workerUrl = new URL('./assistant-worker.mjs', import.meta.url),
  callMs,
  viewsMs,
  backoffMs,
} = {}) {
  const main = createAssistant({ store, config, invitations, docReview });
  const decided = workerMode(store, config);
  if (decided.mode === 'inline') {
    return {
      ...main,
      mode: 'inline',
      inFlight: () => 0,
      status: () => ({ mode: 'inline', why: decided.why, inFlight: 0, restarts: 0 }),
    };
  }
  const cloned = structuredClone(config);
  // What the workers read of the app's memory: the sheets' columns after each sync (only changes are sent).
  const layouts = layoutsFeed(store, changed => {
    tools.post({ type: 'layouts', layouts: changed });
    views.post({ type: 'layouts', layouts: changed });
  });
  const data = () => ({
    path: decided.path,
    localMode: !!store.localMode,
    spreadsheetId: store.sheets?.spreadsheetId ?? null,
    layouts: layouts.current(),
    google: store.googleState?.() ?? null,
    config: cloned,
  });
  const onMessage = m => {
    if (m?.type === 'changed') main.notifyChanged(m.ownerId, m.page ?? null);
    if (m?.type === 'checks') serveChecks(m.port, { store, checks });
  };
  // How long an idle worker waits before it stops (WORKER_IDLE_MINUTES; server/worker-slot.mjs IDLE_MS by default).
  const idle = config.workerIdleMs !== undefined ? { idleMs: config.workerIdleMs } : {};
  // A few, so two people's chats calling tools at once are not answered one after the other.
  const tools = workerPool({
    role: 'tools',
    url: workerUrl,
    data,
    timeoutMs: callMs ?? config.assistantCallMs ?? CALL_MS,
    backoffMs,
    onMessage,
    ...(config.assistantToolWorkers ? { size: Number(config.assistantToolWorkers) } : {}),
    ...idle,
  });
  const views = workerSlot({
    role: 'views',
    url: workerUrl,
    data,
    timeoutMs: viewsMs ?? VIEWS_MS,
    onMessage,
    onDegraded: () => main.useViews(null),
    ...idle,
  });
  main.useViews({
    list: (rows, titles, have, full = null) =>
      views.call({ type: 'views', rows, titles: [...titles], have: [...have], full: full && [...full] }),
  });
  // The photo archive's disagreements read every envelope (seconds of work when an import changed them).
  main.useCuration({
    summary: query => tools.call({ type: 'curation', what: 'summary', args: [query] }),
    show: (args, context) => tools.call({ type: 'curation', what: 'show', args: [args, context] }),
  });

  // And how Google answers.
  let googleQueued = false;
  const stopLive = store.watchLive?.(() => {
    if (googleQueued || (!tools.alive && !views.alive)) return;
    googleQueued = true;
    setImmediate(() => {
      googleQueued = false;
      if (store.closed) return;
      const state = store.googleState();
      tools.post({ type: 'google', state });
      views.post({ type: 'google', state });
    });
  });

  const rpcError = (id, message) => ({ status: 200, body: { jsonrpc: '2.0', id, error: { code: -32000, message } } });
  return {
    ...main,
    mode: 'worker',
    /** Tool calls running in the worker (a restart waits for them, server/index.mjs drain). */
    inFlight: () => tools.inFlight(),
    status: () => ({ ...tools.status(), views: views.status() }),
    async mcp(headers, body) {
      const name = body?.method === 'tools/call' ? String(body.params?.name ?? '') : null;
      // A chat opens: a tools worker starts now, not with its first call.
      if (body?.method === 'initialize' && !tools.alive && !tools.degraded && !store.draining) tools.call({ type: 'warm' }).catch(() => {});
      if (name === null || MAIN_TOOLS.has(name) || tools.degraded) return main.mcp(headers, body);
      const id = body?.id ?? null;
      // Stopping (a deploy): no new calls; those running finish first.
      if (store.draining) return rpcError(id, 'The app is restarting: call again in a minute.');
      try {
        return await tools.call({ type: 'mcp', headers: { authorization: headers?.authorization }, body }, headers?.authorization ?? null);
      } catch (e) {
        if (e.code === 'DEGRADED') return main.mcp(headers, body);
        return rpcError(id, e.message);
      }
    },
    close() {
      layouts.stop();
      stopLive?.();
      tools.close();
      views.close();
      main.close();
    },
  };
}
