'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const { loadApp } = require('../helpers/load-app');

const CANONICAL_KEYS = [
  'id', 'name', 'backstory', 'selfEsteem', 'socialReputation', 'arcPoints',
  'relationships', 'timeline', 'notes', 'order', 'createdAt', 'updatedAt'
].sort();

test('SCHEMA_VERSION is 1', () => {
  const { SCHEMA_VERSION } = loadApp();
  assert.equal(SCHEMA_VERSION, 1);
});

test('normalizeCharacter returns exact canonical shape and keys', () => {
  const { normalizeCharacter, plain } = loadApp();
  const n = plain(normalizeCharacter({}, 3));
  assert.deepEqual(Object.keys(n).sort(), CANONICAL_KEYS);
  assert.equal(typeof n.id, 'string');
  assert.ok(n.id.length > 0);
  assert.equal(n.name, 'Unnamed');
  assert.equal(n.backstory, '');
  assert.deepEqual(n.selfEsteem, [0, 0, 0]);
  assert.deepEqual(n.socialReputation, [0, 0, 0]);
  assert.deepEqual(n.arcPoints, [0, 0, 0]);
  assert.deepEqual(n.relationships, []);
  assert.deepEqual(n.timeline, []);
  assert.deepEqual(n.notes, []);
  assert.equal(n.order, 3);
  assert.equal(typeof n.createdAt, 'number');
  assert.equal(typeof n.updatedAt, 'number');
});

test('normalizeCharacter handles non-object input safely', () => {
  const { normalizeCharacter, plain } = loadApp();
  for (const input of [null, undefined, 42, 'hello', [], true]) {
    const n = plain(normalizeCharacter(input, 1));
    assert.deepEqual(Object.keys(n).sort(), CANONICAL_KEYS);
    assert.equal(n.name, 'Unnamed');
  }
});

test('buildProfileArrays / normalizeCharacter preserve 0 and never fall back to 50', () => {
  const { normalizeCharacter, plain } = loadApp();
  const fromArrays = plain(normalizeCharacter({
    name: 'Zero',
    selfEsteem: [0, 0, '0'],
    socialReputation: [0, '0', 0]
  }));
  assert.deepEqual(fromArrays.selfEsteem, [0, 0, 0]);
  assert.deepEqual(fromArrays.socialReputation, [0, 0, 0]);
  assert.deepEqual(fromArrays.arcPoints, [0, 0, 0]);

  const fromFlat = plain(normalizeCharacter({
    name: 'Flat',
    se1: 0, se2: '', se3: 'abc',
    sr1: 0, sr2: 0, sr3: null
  }));
  assert.deepEqual(fromFlat.selfEsteem, [0, 0, 0]);
  assert.deepEqual(fromFlat.socialReputation, [0, 0, 0]);

  const negativeArc = plain(normalizeCharacter({ se1: 0, sr1: 5 }));
  assert.deepEqual(negativeArc.arcPoints, [-5, 0, 0]);
});

test('SE/SR values are clamped to 0..5, numeric strings accepted, arcPoints always SE-SR', () => {
  const { normalizeCharacter, plain } = loadApp();
  const n = plain(normalizeCharacter({
    selfEsteem: [-3, 2.5, '5', 99][0] !== undefined ? [-3, 2.5, '9'] : [],
    socialReputation: ['7', -2, 4],
    arcPoints: [999, -999, 50] // conflicting arcPoints must be recomputed from SE/SR
  }));
  assert.deepEqual(n.selfEsteem, [0, 2.5, 5]);
  assert.deepEqual(n.socialReputation, [5, 0, 4]);
  assert.deepEqual(n.arcPoints, [-5, 2.5, 1]);

  const fromFlat = plain(normalizeCharacter({ se1: '3', sr1: '4', se2: 'NaN', sr2: 'Infinity', se3: 1, sr3: 2 }));
  assert.deepEqual(fromFlat.selfEsteem, [3, 0, 1]);
  assert.deepEqual(fromFlat.socialReputation, [4, 0, 2]);
  assert.deepEqual(fromFlat.arcPoints, [-1, 0, -1]);
});

test('legacy arcPoints-only fallback derives SE/SR preserving arc difference', () => {
  const { normalizeCharacter, plain } = loadApp();
  const n = plain(normalizeCharacter({ name: 'Legacy Arc', arcPoints: ['-3', '2', -5] }));
  assert.deepEqual(n.selfEsteem, [0, 2, 0]);
  assert.deepEqual(n.socialReputation, [3, 0, 5]);
  assert.deepEqual(n.arcPoints, [-3, 2, -5]);

  const partial = plain(normalizeCharacter({ arcPoints: ['4'] }));
  assert.deepEqual(partial.arcPoints, [4, 0, 0]);

  const allInvalid = plain(normalizeCharacter({ arcPoints: ['abc', '', null] }));
  assert.deepEqual(allInvalid.selfEsteem, [0, 0, 0]);
  assert.deepEqual(allInvalid.arcPoints, [0, 0, 0]);

  // SE/SR fields present (even zeros) take precedence over arcPoints.
  const explicitZero = plain(normalizeCharacter({ se1: 0, sr1: 0, arcPoints: [4, 0, 0] }));
  assert.deepEqual(explicitZero.arcPoints, [0, 0, 0]);
});

test('relationships are sanitized, deduped, self-links dropped, desc preserved', () => {
  const { normalizeCharacter, plain } = loadApp();
  const n = plain(normalizeCharacter({
    id: 'me',
    relationships: [
      { targetId: 'a', type: '  friend  ', desc: '  met in act 1  ' },
      { targetId: 'a', type: 'rival' },
      { targetId: 'b', type: '', description: 'sibling of' },
      { targetId: 'me', type: 'self' },
      { targetId: '', type: 'nobody' },
      { targetId: 123, type: 'numeric-id' },
      null,
      'string-not-obj'
    ]
  }));
  assert.deepEqual(n.relationships, [
    { targetId: 'a', type: 'friend', desc: 'met in act 1' },
    { targetId: 'b', type: 'related', desc: 'sibling of' },
    { targetId: '123', type: 'numeric-id', desc: '' }
  ]);

  assert.deepEqual(plain(normalizeCharacter({ relationships: 'broken' })).relationships, []);
});

test('timeline normalizes strings, legacy event field, missing/duplicate IDs', () => {
  const { normalizeCharacter, plain } = loadApp();
  const n = plain(normalizeCharacter({
    timeline: [
      'Plain string event',
      { id: 't1', event: 'Legacy event title', date: ' Act 1 ', desc: 'detail' },
      { id: 't1', title: 'Duplicate id event' },
      { title: '' },
      { event: '   ' },
      null,
      7
    ]
  }));
  assert.equal(n.timeline.length, 3);
  assert.equal(n.timeline[0].title, 'Plain string event');
  assert.equal(n.timeline[0].date, '');
  assert.equal(n.timeline[1].title, 'Legacy event title');
  assert.equal(n.timeline[1].date, 'Act 1');
  assert.equal(n.timeline[1].desc, 'detail');
  assert.equal(n.timeline[2].title, 'Duplicate id event');
  const ids = n.timeline.map(t => t.id);
  assert.ok(ids.every(id => typeof id === 'string' && id.length > 0));
  assert.equal(new Set(ids).size, 3, 'timeline IDs must be unique');
  for (const item of n.timeline) {
    assert.deepEqual(Object.keys(item).sort(), ['date', 'desc', 'id', 'title']);
  }
});

test('string notes become independent note objects with unique IDs (deleting one keeps others)', () => {
  const { normalizeCharacter, plain } = loadApp();
  const n = plain(normalizeCharacter({
    notes: ['first note', { content: 'second', createdAt: 1700000000000 }, { text: 'third', id: 'n3' }, '', null]
  }));
  assert.equal(n.notes.length, 3);
  assert.deepEqual(n.notes.map(x => x.content), ['first note', 'second', 'third']);
  assert.equal(n.notes[1].id !== undefined && n.notes[1].createdAt, 1700000000000);
  assert.equal(n.notes[2].id, 'n3');
  const ids = n.notes.map(x => x.id);
  assert.ok(ids.every(Boolean));
  assert.equal(new Set(ids).size, 3);

  const remaining = n.notes.filter(x => x.id !== ids[0]);
  assert.equal(remaining.length, 2);
  assert.deepEqual(remaining.map(x => x.content), ['second', 'third']);
});

test('normalizeCharacter preserves canonical characters unchanged (idempotent)', () => {
  const { normalizeCharacter, plain } = loadApp();
  const canonical = {
    id: 'c1',
    name: 'Ophelia',
    backstory: 'Line 1\nLine 2',
    selfEsteem: [2, 1, 0],
    socialReputation: [3, 2, 1],
    arcPoints: [-1, -1, -1],
    relationships: [{ targetId: 'c2', type: 'lover', desc: 'Tragic love' }],
    timeline: [{ id: 'e1', title: 'Merry', date: 'Act 1', desc: '' }],
    notes: [{ id: 'n1', content: 'Rosemary', createdAt: 1700000000000 }],
    order: 4,
    createdAt: 1700000000000,
    updatedAt: 1700000100000
  };
  assert.deepEqual(plain(normalizeCharacter(canonical, 0)), canonical);
});

test('ensureUniqueCharacterIds gives duplicate character IDs distinct fresh IDs', () => {
  const { ensureUniqueCharacterIds, plain } = loadApp();
  const input = [{ id: 'dup', name: 'A' }, { id: 'dup', name: 'B' }, { id: 'ok', name: 'C' }];
  const out = plain(ensureUniqueCharacterIds(input));
  assert.notEqual(out[0].id, out[1].id);
  assert.equal(out[2].id, 'ok');
  assert.equal(out[0].id, 'dup', 'first occurrence keeps its ID');
});

test('buildProjectBackup emits canonical schemaVersion 1 backup object', () => {
  const { buildProjectBackup, plain } = loadApp();
  const backup = plain(buildProjectBackup({
    name: '  My Play  ',
    author: 42,
    characters: [{ id: 'a', name: 'A', se1: 0, sr1: 0 }]
  }));
  assert.equal(backup.schemaVersion, 1);
  assert.equal(backup.app, 'persona');
  assert.ok(!Number.isNaN(Date.parse(backup.exportedAt)));
  assert.deepEqual(Object.keys(backup.project).sort(), ['author', 'characters', 'name']);
  assert.equal(backup.project.name, 'My Play');
  assert.equal(backup.project.author, '42');
  assert.equal(backup.project.characters.length, 1);
  assert.deepEqual(backup.project.characters[0].selfEsteem, [0, 0, 0]);

  const empty = plain(buildProjectBackup());
  assert.equal(empty.project.name, 'Untitled Project');
  assert.equal(empty.project.author, '');
  assert.deepEqual(empty.project.characters, []);
});

test('slugifyFilename produces safe kebab-case slugs with fallback', () => {
  const { slugifyFilename } = loadApp();
  assert.equal(slugifyFilename('  Hamlet: The Play! '), 'hamlet-the-play');
  assert.equal(slugifyFilename('Hamlet (Sample)'), 'hamlet-sample');
  assert.equal(slugifyFilename('   ', 'fallback'), 'fallback');
  assert.equal(slugifyFilename('../../etc/passwd'), 'etc-passwd');
});
