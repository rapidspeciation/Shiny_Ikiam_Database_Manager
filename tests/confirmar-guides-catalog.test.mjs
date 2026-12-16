import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const repo = join(dirname(fileURLToPath(import.meta.url)), '..');
const confirmarDir = join(repo, 'frontend', 'public', 'identificar', 'confirmar');

describe('Confirmar 74-card field guides catalog', () => {
  it('matches confirmar_visual_manifest.json 74/74 with zero CAM ID leaks', () => {
    const catalogRaw = readFileSync(join(confirmarDir, 'confirmar_guides_catalog.json'), 'utf8');
    const catalog = JSON.parse(catalogRaw);
    const manifest = JSON.parse(readFileSync(join(confirmarDir, 'confirmar_visual_manifest.json'), 'utf8'));

    assert.equal(catalog.schema, 'confirmar-guides-catalog/1');
    assert.equal(catalog.counts.total_guides, 74);
    assert.equal(catalog.guides.length, 74);
    assert.equal(/\bCAM\d{5,7}\b/i.test(catalogRaw), false, 'public catalog must not leak CAM IDs');

    const activeIds = new Set();
    for (const pair of Object.values(manifest.pairs)) {
      for (const route of pair.routes) {
        if (route.status === 'active' && route.card_id) activeIds.add(route.card_id);
      }
    }
    assert.equal(activeIds.size, 74);

    const catalogIds = new Set(catalog.guides.map(g => g.card_id));
    assert.deepEqual([...catalogIds].sort(), [...activeIds].sort());

    for (const cid of ['w6_01', 'w7_21', 'p01_east_napo', 'w3b_12', 'w6_06']) {
      const g = catalog.guides.find(x => x.card_id === cid);
      assert.ok(g, `missing ${cid}`);
      assert.ok(g.en.field_tip?.body, `${cid} missing EN field_tip`);
      assert.ok(g.es.field_tip?.body, `${cid} missing ES field_tip`);
    }
  });
});
