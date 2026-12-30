'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const {
  loadApp,
  DEMO_JSON_PATH,
  readIndexHtml,
  extractEmbeddedSampleText
} = require('../helpers/load-app');

const CANONICAL_KEYS = [
  'id', 'name', 'backstory', 'selfEsteem', 'socialReputation', 'arcPoints',
  'relationships', 'timeline', 'notes', 'order', 'createdAt', 'updatedAt'
].sort();

test('demo-hamlet.json is canonical and identical to embedded sample data', () => {
  const onDisk = JSON.parse(fs.readFileSync(DEMO_JSON_PATH, 'utf8'));
  const embedded = JSON.parse(extractEmbeddedSampleText(readIndexHtml()));
  assert.deepStrictEqual(onDisk, embedded);
  assert.deepStrictEqual(onDisk, loadApp().sampleData);

  assert.equal(onDisk.schemaVersion, 1);
  assert.equal(onDisk.app, 'persona');
  assert.equal(onDisk.project.name, 'Hamlet (Sample)');
  assert.equal(onDisk.project.author, 'William Shakespeare');
  assert.equal(onDisk.project.characters.length, 7);
});

test('demo-hamlet.json characters obey all canonical invariants and sample conventions', () => {
  const { normalizeCharacter, plain } = loadApp();
  const chars = JSON.parse(fs.readFileSync(DEMO_JSON_PATH, 'utf8')).project.characters;
  const ids = new Set(chars.map(c => c.id));
  assert.equal(ids.size, chars.length, 'character IDs unique');

  chars.forEach((c, i) => {
    assert.deepEqual(Object.keys(c).sort(), CANONICAL_KEYS);
    assert.equal(c.selfEsteem.length, 3);
    assert.equal(c.socialReputation.length, 3);
    assert.equal(c.arcPoints.length, 3);
    for (let k = 0; k < 3; k++) {
      assert.ok(c.selfEsteem[k] >= 0 && c.selfEsteem[k] <= 5);
      assert.ok(c.socialReputation[k] >= 0 && c.socialReputation[k] <= 5);
      assert.equal(c.arcPoints[k], c.selfEsteem[k] - c.socialReputation[k]);
    }
    assert.equal(c.order, i);
    assert.ok(!('se1' in c) && !('event' in c));

    assert.ok(c.timeline.every(t => typeof t.title === 'string' && t.title.length > 0 && !('event' in t)));
    assert.equal(new Set(c.timeline.map(t => t.id)).size, c.timeline.length);
    assert.ok(c.notes.every(n => n && typeof n === 'object' && typeof n.id === 'string' && typeof n.content === 'string' && typeof n.createdAt === 'number'));
    assert.equal(new Set(c.notes.map(n => n.id)).size, c.notes.length);

    const targets = c.relationships.map(r => r.targetId);
    assert.ok(targets.every(t => ids.has(t) && t !== c.id));
    assert.equal(new Set(targets).size, targets.length);
    assert.ok(c.relationships.every(r => typeof r.type === 'string' && r.type.length > 0 && typeof r.desc === 'string'));

    // Canonical records normalize idempotently.
    assert.deepEqual(plain(normalizeCharacter(c, i)), c);
  });

  // Cross-link integrity: every relationship target exists, sample SE preserved on import.
  const hamlet = chars.find(c => c.name === 'Hamlet');
  const claudiusRel = hamlet.relationships.find(r => r.targetId === 'hamlet-002');
  assert.equal(claudiusRel.type, 'nephew-uncle', 'source-target role convention: Hamlet is nephew to uncle Claudius');
  assert.deepEqual(hamlet.selfEsteem, [4, 2, 1]);
});

test('parseImportPayload accepts canonical, legacy, {characters}, and bare array shapes', () => {
  const { parseImportPayload, plain, sampleData } = loadApp();
  const chars = sampleData.project.characters;

  assert.equal(parseImportPayload(sampleData).length, 7);
  assert.deepEqual(plain(parseImportPayload(sampleData)), chars);

  const legacy = { version: '1.0', project: { name: 'Old', characters: [chars[0]] } };
  assert.equal(parseImportPayload(legacy).length, 1);

  assert.equal(parseImportPayload({ characters: [chars[0], chars[1]] }).length, 2);
  assert.equal(parseImportPayload([chars[0], null, 'junk', 3]).length, 1);
});

test('parseImportPayload rejects unrecognized JSON and future schema versions descriptively', () => {
  const { parseImportPayload } = loadApp();
  for (const bad of [null, undefined, 42, 'abc', true, {}, { foo: 1 }, { project: {} }, [], { characters: [] }, { project: { characters: [] } }, { characters: [null, 'x'] }]) {
    assert.throws(() => parseImportPayload(bad), /Unsupported JSON format|No characters found/);
  }
  assert.throws(() => parseImportPayload({ schemaVersion: 99, project: { characters: [{ name: 'X' }] } }), /newer schema version/i);
});

test('buildImportedCharacters assigns fresh IDs, remaps links, avoids collisions', () => {
  const { buildImportedCharacters, plain } = loadApp();
  const existing = [{
    id: 'existing-1',
    name: 'Existing',
    relationships: [{ targetId: 'keep-me', type: 'ally', desc: '' }]
  }];
  const existingSnapshot = JSON.parse(JSON.stringify(existing));

  const rawList = [
    {
      id: 'existing-1', // deliberately collides with an existing character ID
      name: 'New A',
      selfEsteem: [4, 0, 2],
      socialReputation: [1, 0, 5],
      relationships: [
        { targetId: 'orig-b', type: 'rival', desc: 'act 3 duel' },
        { targetId: 'missing-id', type: 'ghost' },
        { targetId: 'existing-1', type: 'self-id-collision' }
      ]
    },
    {
      id: 'orig-b',
      name: 'New B',
      relationships: [{ targetId: 'existing-1', type: 'back-link' }]
    }
  ];
  const rawSnapshot = JSON.parse(JSON.stringify(rawList));

  const result = plain(buildImportedCharacters(rawList, existing));
  assert.equal(result.added, 2);
  assert.equal(result.skipped, 0);
  assert.deepEqual(existing, existingSnapshot, 'existing characters array is not mutated');
  assert.deepEqual(rawList, rawSnapshot, 'input objects are not mutated');

  const [a, b] = result.characters;
  assert.notEqual(a.id, 'existing-1');
  assert.notEqual(b.id, 'orig-b');
  assert.notEqual(a.id, b.id);

  // Link to 'orig-b' is remapped to New B's new ID; dangling dropped; 'existing-1' is a self-link for New A's oldId
  // so normalizeCharacter drops targetId === raw.id === 'existing-1' before remapping.
  assert.deepEqual(a.relationships, [{ targetId: b.id, type: 'rival', desc: 'act 3 duel' }]);
  // Link from New B to 'existing-1' resolves via idMap to New A's new ID (since raw New A had id 'existing-1').
  assert.deepEqual(b.relationships, [{ targetId: a.id, type: 'back-link', desc: '' }]);
});

test('buildImportedCharacters skips existing names but links new characters to the existing match', () => {
  const { buildImportedCharacters, plain } = loadApp();
  const existing = [
    { id: 'ex-hamlet', name: 'Hamlet', order: 5, relationships: [] },
    { id: 'ex-other', name: 'Other', order: 2, relationships: [] }
  ];

  const raw = [
    { id: 'h-old', name: 'Hamlet', selfEsteem: [5, 5, 5] }, // skipped by name
    {
      id: 'new-1',
      name: 'Fortinbras',
      relationships: [{ targetId: 'h-old', type: 'rival' }]
    },
    { id: 'dup-name-1', name: 'Twin', relationships: [] },
    { id: 'dup-name-2', name: 'Twin', relationships: [] },
    {
      id: 'dup-name-3',
      name: 'Third',
      relationships: [{ targetId: 'dup-name-2', type: 'knows' }]
    }
  ];

  const result = plain(buildImportedCharacters(raw, existing));
  assert.equal(result.added, 3); // Fortinbras, first Twin, Third
  assert.equal(result.skipped, 2); // existing Hamlet + second Twin

  const byName = name => result.characters.find(c => c.name === name);
  assert.deepEqual(byName('Fortinbras').relationships, [
    { targetId: 'ex-hamlet', type: 'rival', desc: '' }
  ]);

  const twin = byName('Twin');
  assert.deepEqual(byName('Third').relationships, [
    { targetId: twin.id, type: 'knows', desc: ''
    }
  ]);

  // New characters get orders after max(existing orders) = 5.
  const orders = result.characters.map(c => c.order);
  assert.ok(orders.every(o => o > 5));
});

test('buildImportedCharacters resolves Bible/CSV {character, type} relationships by name', () => {
  const { buildImportedCharacters, plain } = loadApp();
  const existing = [{ id: 'existing-ophelia', name: 'Ophelia', relationships: [] }];
  const raw = [
    {
      id: 'x',
      name: 'Laertes',
      relationships: [
        { character: 'Ophelia', type: 'brother-sister', desc: 'sibling' },
        { character: 'Hamlet', type: 'rival' }, // forward reference to another imported character
        { character: 'Nonexistent', type: 'ghost' }, // unknown name dropped
        { character: 'Hamlet', type: 'other' } // duplicate target deduped
      ]
    },
    {
      id: 'y',
      name: 'Hamlet',
      relationships: [{ character: 'Laertes', type: 'rival' }]
    }
  ];

  const result = plain(buildImportedCharacters(raw, existing));
  assert.equal(result.added, 2);
  const laertes = result.characters.find(c => c.name === 'Laertes');
  const hamlet = result.characters.find(c => c.name === 'Hamlet');
  assert.deepEqual(laertes.relationships, [
    { targetId: 'existing-ophelia', type: 'brother-sister', desc: 'sibling' },
    { targetId: hamlet.id, type: 'rival', desc: '' }
  ]);
  assert.deepEqual(hamlet.relationships, [
    { targetId: laertes.id, type: 'rival', desc: '' }
  ]);
});

test('malicious imported IDs are replaced and never propagated as links', () => {
  const { buildImportedCharacters, plain } = loadApp();
  const evilId = 'x"><img src=x onerror="window.__xss=1">';
  const raw = [
    { id: evilId, name: 'Safe Name', relationships: [] },
    {
      id: 'b',
      name: 'Other',
      relationships: [
        { targetId: evilId, type: 'enemy" onclick="alert(1)' },
        { targetId: 'x" autofocus onfocus="alert(1)', type: 'bad' }
      ]
    }
  ];
  const result = plain(buildImportedCharacters(raw, []));
  assert.equal(result.added, 2);
  for (const c of result.characters) {
    assert.ok(!c.id.includes('<') && !c.id.includes('"') && !c.id.includes(' '));
  }
  const other = result.characters.find(c => c.name === 'Other');
  const safe = result.characters.find(c => c.name === 'Safe Name');
  // Link to first character's original evil ID is remapped to safe fresh ID; arbitrary non-existent target dropped.
  assert.deepEqual(other.relationships, [{ targetId: safe.id, type: 'enemy" onclick="alert(1)', desc: '' }]);
});
