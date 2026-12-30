'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const { loadApp } = require('../helpers/load-app');

const EXPECTED_HEADERS = [
  'name', 'backstory', 'se1', 'se2', 'se3', 'sr1', 'sr2', 'sr3',
  'psychIndex', 'arcPoints', 'relationships', 'notes'
];

test('charactersToCsv writes canonical headers and numeric psychIndex (never undefined or 50 default)', () => {
  const { charactersToCsv, parseCsv, normalizeCharacter, plain } = loadApp();
  const chars = plain([
    normalizeCharacter({ name: 'Zero Hero', selfEsteem: [0, 0, 0], socialReputation: [0, 0, 0] }, 0),
    normalizeCharacter({ name: 'Negative Arc', selfEsteem: [0, 1, 2], socialReputation: [3, 4, 5] }, 1)
  ]);
  const csv = charactersToCsv(chars);
  const rows = parseCsv(csv);
  assert.deepEqual(plain(rows[0]), EXPECTED_HEADERS);
  assert.equal(rows.length, 3);

  // Explicit per-column checks:
  assert.equal(rows[1][2], '0');
  assert.equal(rows[1][8], '0', 'psychIndex for all-zero arc is 0, not undefined or 50');
  assert.equal(rows[1][9], '0;0;0');

  assert.equal(rows[2][8], '-9', 'psychIndex column is sum of arcs (-3 + -3 + -3 = -9 for [0,1,2]-[3,4,5])');
  assert.equal(rows[2][9], '-3;-3;-3');
  assert.ok(!rows[2].some(cell => cell === 'undefined' || cell.includes('NaN')));
});

test('CSV round-trip preserves SE/SR (including zeros), arcs, commas, quotes, newlines, and relationships', () => {
  const { charactersToCsv, parseCharactersCsv, buildImportedCharacters, normalizeCharacter, plain } = loadApp();

  const rawChars = [
    {
      id: 'one',
      name: 'Last, "First"\nLine Two',
      backstory: 'Has, commas and "quotes" and\r\nCRLF newlines, plus =formula-like text later',
      selfEsteem: [0, 5, 2],
      socialReputation: [5, 0, 3],
      relationships: [],
      notes: ['note with, comma and "quotes"', 'line\nbreak note'],
      order: 0,
      createdAt: 1700000000000,
      updatedAt: 1700000000000
    },
    {
      id: 'two',
      name: 'Target "Alpha", Jr.',
      backstory: '',
      selfEsteem: [0, 0, 0],
      socialReputation: [0, 0, 0],
      relationships: [{ targetId: 'one', type: 'rival', desc: 'ignored by CSV format' }],
      notes: [],
      order: 1,
      createdAt: 1700000000000,
      updatedAt: 1700000000000
    }
  ];
  const normalized = plain(rawChars.map((c, i) => normalizeCharacter(c, i)));
  normalized[0].relationships = [{ targetId: normalized[1].id, type: 'rival', desc: '' }];

  const csv = charactersToCsv(normalized);
  const parsedRows = plain(parseCharactersCsv(csv));
  assert.equal(parsedRows.length, 2);

  // Simulate importing into a fresh project via buildImportedCharacters.
  const imported = plain(buildImportedCharacters(parsedRows, []).characters);
  assert.equal(imported.length, 2);

  const a = imported.find(c => c.name === normalized[0].name);
  const b = imported.find(c => c.name === normalized[1].name);
  assert.ok(a && b, 'names with commas, quotes and newlines round-trip exactly');
  assert.equal(a.backstory, normalized[0].backstory, 'backstory commas/quotes/newlines preserved');
  assert.deepEqual(a.selfEsteem, [0, 5, 2]);
  assert.deepEqual(a.socialReputation, [5, 0, 3]);
  assert.deepEqual(a.arcPoints, [-5, 5, -1]);
  assert.deepEqual(b.selfEsteem, [0, 0, 0]);
  assert.deepEqual(b.arcPoints, [0, 0, 0]);
  assert.deepEqual(a.notes.map(n => n.content), normalized[0].notes.map(n => n.content));
  assert.deepEqual(a.relationships, [{ targetId: b.id, type: 'rival', desc: '' }]);
  assert.deepEqual(b.relationships, [{ targetId: a.id, type: 'rival', desc: '' }]);
});

test('parseCsv is RFC-4180 compliant: CRLF/LF, embedded newlines, escaped quotes, BOM, blank rows', () => {
  const { parseCsv, plain } = loadApp();
  const input = '\uFEFF"name","backstory"\r\n\r\n"A, B","He said ""hi""\r\nSecond line"\n"C",unquoted\r\n"D",\n';
  const rows = plain(parseCsv(input));
  assert.deepEqual(rows, [
    ['name', 'backstory'],
    ['A, B', 'He said "hi"\r\nSecond line'],
    ['C', 'unquoted'],
    ['D', '']
  ]);
  assert.deepEqual(plain(parseCsv('')), []);
});

test('CSV formula injection guard applies to text fields and reverses cleanly on import (not numbers)', () => {
  const { charactersToCsv, parseCharactersCsv, parseImportText, buildImportedCharacters, csvEscape, plain } = loadApp();

  assert.equal(csvEscape('=SUM(A1:A2)', true), '"\'=SUM(A1:A2)"');
  assert.equal(csvEscape('-3', false), '"-3"');

  const raw = [
    { name: '=evil()', backstory: '+start', notes: ['-note'], selfEsteem: [0, 0, 0], socialReputation: [3, 0, 0] },
    { name: '@mention', backstory: '-dash', relationships: [] }
  ];
  const csv = charactersToCsv(raw);
  assert.ok(csv.includes('"\'=evil()"'));
  assert.ok(csv.includes('"\'+start"'));
  assert.ok(csv.includes('"-3;0;0"'), 'arcPoints numeric string has no formula prefix');

  const imported = plain(buildImportedCharacters(plain(parseImportText(csv, 'data.csv')), []).characters);
  assert.equal(imported.length, 2);
  const evil = imported.find(c => c.backstory === '+start');
  assert.equal(evil.name, '=evil()');
  assert.equal(evil.backstory, '+start');
  assert.deepEqual(evil.notes.map(n => n.content), ['-note']);
  const mention = imported.find(c => c.backstory === '-dash');
  assert.equal(mention.name, '@mention');

  // Raw CSV fields that were never escaped with a leading apostrophe are untouched.
  const rawCsv = 'name,backstory,se1,se2,se3,sr1,sr2,sr3,psychIndex,arcPoints,relationships,notes\n"=x","=y","0","0","0","0","0","0","0","0;0;0","",""\n';
  const direct = plain(parseCharactersCsv(rawCsv));
  assert.equal(direct[0].name, '=x', 'text without guard apostrophe is left untouched');
  assert.equal(direct[0].backstory, '=y');
});

test('legacy 6-column CSV imports arcPoints without defaulting to 50', () => {
  const { parseImportText, buildImportedCharacters, normalizeCharacter, plain } = loadApp();
  const legacyCsv = [
    'name,backstory,psychIndex,arcPoints,relationships,notes',
    '"Hero","Old backstory",50,"0;-2;3","","note one; note two"',
    '"ZeroArc","",undefined,"0;0;0","",""'
  ].join('\r\n');

  const rawList = plain(parseImportText(legacyCsv, 'legacy.csv'));
  const imported = plain(buildImportedCharacters(rawList, []).characters);
  assert.equal(imported.length, 2);
  assert.deepEqual(imported[0].arcPoints, [0, -2, 3]);
  assert.deepEqual(imported[0].selfEsteem, [0, 0, 3]);
  assert.deepEqual(imported[0].socialReputation, [0, 2, 0]);
  assert.deepEqual(imported[0].notes.map(n => n.content), ['note one', 'note two']);
  assert.deepEqual(imported[1].arcPoints, [0, 0, 0]);
  assert.deepEqual(imported[1].selfEsteem, [0, 0, 0]);

  const clamped50 = plain(normalizeCharacter({ arcPoints: [50, -50, 'x'] }));
  assert.deepEqual(clamped50.arcPoints, [5, -5, 0], 'arcPoints clamped to -5..5 even from bogus legacy 50 values');
});

test('CSV parser uses header names regardless of column order and rejects malformed CSVs', () => {
  const { parseImportText } = loadApp();
  const reordered = 'backstory,name,sr3,se1\n"story","Name",5,0\n';
  const rows = parseImportText(reordered, 'reordered.csv');
  assert.equal(rows.length, 1);
  assert.equal(rows[0].name, 'Name');
  assert.equal(rows[0].backstory, 'story');
  assert.equal(rows[0].se1, '0');
  assert.equal(rows[0].sr3, '5');

  assert.throws(() => parseImportText('', 'empty.csv'), /CSV file is empty/);
  assert.throws(() => parseImportText('backstory\n"foo"\n', 'noname.csv'), /missing a "name" column/);
  assert.throws(() => parseImportText('name,backstory\n', 'onlyheader.csv'), /No character rows/);
});

test('Character Bible CSV export is explicitly rejected on import with a helpful message', () => {
  const { App, parseImportText } = loadApp();
  App.characters = [{ id: '1', name: 'A', backstory: '', selfEsteem: [0, 0, 0], socialReputation: [0, 0, 0], arcPoints: [0, 0, 0], relationships: [], timeline: [], notes: [] }];
  App.projectTitle = 'Test Project';
  App.projectAuthor = 'Author';

  let captured = null;
  App.downloadFile = (content, filename, type) => { captured = { content, filename, type }; };
  App.showToast = () => {};

  App.exportBibleCsv();
  assert.ok(captured.filename.endsWith('-character-bible.csv'));
  assert.throws(() => parseImportText(captured.content, captured.filename), /Character Bible CSV exports cannot be imported/);

  // Also reject header snippets without the leading metadata block.
  assert.throws(() => parseImportText('Character Name,Backstory,SE Act 1\n"A","b",1\n', 'bible.csv'), /Character Bible CSV/);
});

test('Bible JSON export imports with relationships resolved by name and canonical filenames differ from backups', () => {
  const { App, parseImportText, buildImportedCharacters } = loadApp();
  App.characters = [
    { id: '1', name: 'Alpha', backstory: 'a', selfEsteem: [2, 0, 1], socialReputation: [1, 0, 0], arcPoints: [1, 0, 1], relationships: [{ targetId: '2', type: 'ally', desc: 'linked' }], timeline: [], notes: [] },
    { id: '2', name: 'Beta', backstory: 'b', selfEsteem: [0, 0, 0], socialReputation: [0, 0, 0], arcPoints: [0, 0, 0], relationships: [], timeline: [], notes: [] }
  ];
  App.projectTitle = 'Bible Test';
  App.projectAuthor = 'Writer';
  App.showToast = () => {};

  const downloads = [];
  App.downloadFile = (content, filename, type) => { downloads.push({ content, filename, type }); };

  App.exportBibleJson();
  App.exportJson();
  App.exportBibleCsv();
  App.exportCsv();

  const bibleJson = downloads[0];
  const backupJson = downloads[1];
  const bibleCsv = downloads[2];
  const normalCsv = downloads[3];

  assert.equal(bibleJson.filename, 'bible-test-character-bible.json');
  assert.equal(backupJson.filename, 'bible-test-backup.json');
  assert.equal(bibleCsv.filename, 'bible-test-character-bible.csv');
  assert.equal(normalCsv.filename, 'bible-test-characters.csv');

  // Backup is restorable via canonical backup format.
  const backupParsed = JSON.parse(backupJson.content);
  assert.equal(backupParsed.schemaVersion, 1);
  assert.equal(backupParsed.app, 'persona');
  assert.equal(backupParsed.project.name, 'Bible Test');
  assert.equal(backupParsed.project.author, 'Writer');
  assert.equal(backupParsed.project.characters.length, 2);
  assert.equal(backupParsed.project.characters[0].relationships[0].desc, 'linked');

  // Bible JSON is also accepted via {character, type} name resolution.
  const bibleChars = parseImportText(bibleJson.content, bibleJson.filename);
  const imported = buildImportedCharacters(JSON.parse(JSON.stringify(bibleChars)), []);
  const alpha = imported.characters.find(c => c.name === 'Alpha');
  const beta = imported.characters.find(c => c.name === 'Beta');
  assert.equal(alpha.relationships.length, 1);
  assert.equal(alpha.relationships[0].targetId, beta.id);
  assert.equal(alpha.relationships[0].type, 'ally');

  assert.throws(() => parseImportText(bibleCsv.content, bibleCsv.filename), /Character Bible CSV/);
});
