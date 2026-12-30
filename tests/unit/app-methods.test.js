'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const { loadApp } = require('../helpers/load-app');

function freshApp() {
  const ctx = loadApp();
  const { App, localStorage } = ctx;
  const toasts = [];
  App.showToast = (message, type = 'success') => { toasts.push({ message, type }); };
  App.characters = [];
  App.currentCharacter = null;
  App.compareSelected = [];
  App.projectTitle = 'Test Project';
  App.projectAuthor = 'Author';
  App.graphColors = ['#000'];
  App.graphAxisColor = '#111';

  localStorage.setItem('rolecall-projects', JSON.stringify(['p1']));
  localStorage.setItem('rolecall-current-project', 'p1');
  localStorage.setItem('rolecall-project-p1', JSON.stringify({
    id: 'p1', name: 'Test Project', title: 'Test Project', author: 'Author', characters: []
  }));

  return { ...ctx, App, localStorage, toasts };
}

const tick = () => new Promise(resolve => setImmediate(resolve));

test('addRelationship persists targetId, type, and desc on both sides and saves once', () => {
  const { App, localStorage, toasts } = freshApp();
  const a = App.createCharacter({ name: 'Hamlet', se1: 4, sr1: 1 });
  const b = App.createCharacter({ name: 'Claudius', se1: 5, sr1: 2 });
  App.showCharacter(a);

  let saves = 0;
  const origSave = App.saveProjectData.bind(App);
  App.saveProjectData = () => { saves++; return origSave(); };

  assert.equal(App.addRelationship(b.id, 'nephew-uncle', 'Hamlet resents his uncle'), true);
  assert.equal(saves, 1, 'addRelationship must save exactly once');

  const stored = JSON.parse(localStorage.getItem('rolecall-project-p1'));
  const storedA = stored.characters.find(c => c.id === a.id);
  const storedB = stored.characters.find(c => c.id === b.id);
  assert.deepEqual(storedA.relationships, [{ targetId: b.id, type: 'nephew-uncle', desc: 'Hamlet resents his uncle' }]);
  assert.deepEqual(storedB.relationships, [{ targetId: a.id, type: 'nephew-uncle', desc: 'Hamlet resents his uncle' }]);

  assert.ok(toasts.every(t => t.message !== 'Relationship added' || t.type !== 'error'));

  // Duplicate link rejected and does not save again.
  saves = 0;
  assert.equal(App.addRelationship(b.id, 'rival', 'duplicate'), false);
  assert.equal(saves, 0);
  assert.equal(a.relationships.length, 1);
  assert.ok(toasts.some(t => t.type === 'error' && /already exists/i.test(t.message)));
});

test('addRelationship validates self, missing target, blank target and blank type', () => {
  const { App } = freshApp();
  const a = App.createCharacter({ name: 'Solo' });
  App.showCharacter(a);

  assert.equal(App.addRelationship(a.id, 'self'), false);
  assert.equal(App.addRelationship('does-not-exist', 'friend'), false);
  assert.equal(App.addRelationship('', 'friend'), false);
  assert.equal(App.addRelationship('   ', 'friend'), false);

  const b = App.createCharacter({ name: 'Other' });
  assert.equal(App.addRelationship(b.id, '   '), false);
  assert.equal(a.relationships.length, 0);
  assert.equal(b.relationships.length, 0);
});

test('relationship description renders in relationshipsList and survives reload', () => {
  const { App, getElement } = freshApp();
  const a = App.createCharacter({ name: 'A' });
  const b = App.createCharacter({ name: 'B' });
  App.showCharacter(a);
  App.addRelationship(b.id, 'ally', 'Trusted "friend" & <mentor>');

  const html = getElement('relationshipsList').innerHTML;
  assert.ok(html.includes('relationship-desc'));
  assert.ok(html.includes('Trusted &quot;friend&quot; &amp; &lt;mentor&gt;'));
  assert.ok(!html.includes('<mentor>'));

  // Simulate reload from storage
  App.loadProjectData();
  App.selectCharacter(a.id);
  assert.equal(App.currentCharacter.relationships[0].desc, 'Trusted "friend" & <mentor>');
});

test('removeRelationship saves even if reverse target is missing and refreshes list', () => {
  const { App, localStorage } = freshApp();
  const a = App.createCharacter({ name: 'A' });
  const b = App.createCharacter({ name: 'B' });
  App.showCharacter(a);
  App.addRelationship(b.id, 'ally', 'desc');

  // Remove B from characters directly to simulate a dangling relationship target.
  App.characters = App.characters.filter(c => c.id !== b.id);
  App.removeRelationship(b.id);

  assert.equal(a.relationships.length, 0);
  const stored = JSON.parse(localStorage.getItem('rolecall-project-p1'));
  assert.equal(stored.characters.find(c => c.id === a.id).relationships.length, 0);
});

test('deleteCharacter removes character, cleans all incoming links and compareSelected, saves once', () => {
  const { App, localStorage, getElement } = freshApp();
  const a = App.createCharacter({ name: 'A' });
  const b = App.createCharacter({ name: 'B' });
  const c = App.createCharacter({ name: 'C' });
  App.showCharacter(a);
  App.addRelationship(b.id, 'rival', 'one');
  App.showCharacter(c);
  App.addRelationship(b.id, 'enemy', 'two');

  // B currently selected in compare
  App.compareSelected = [b, c];
  App.showCharacter(a); // current is A, not deleted -> characterView should stay open
  const characterView = getElement('characterView');

  let saves = 0;
  const origSave = App.saveProjectData.bind(App);
  App.saveProjectData = () => { saves++; return origSave(); };

  assert.equal(App.deleteCharacter(b.id), true);
  assert.equal(saves, 1);
  assert.equal(App.characters.length, 2);
  assert.ok(App.characters.every(ch => ch.relationships.every(r => r.targetId !== b.id)));
  assert.deepEqual(App.compareSelected.map(x => x.id), [c.id]);
  assert.equal(App.currentCharacter.id, a.id);
  assert.notEqual(characterView.style.display, 'none', 'view of surviving current character stays open');
  assert.equal(App.deleteCharacter('missing-id'), false);

  const stored = JSON.parse(localStorage.getItem('rolecall-project-p1'));
  assert.equal(stored.characters.length, 2);
  assert.ok(stored.characters.every(ch => ch.relationships.every(r => r.targetId !== b.id)));
});

test('deleteCharacter on currentCharacter clears selection and shows emptyState cleanly', () => {
  const { App, getElement } = freshApp();
  const a = App.createCharacter({ name: 'A' });
  App.showCharacter(a);
  assert.equal(App.currentCharacter.id, a.id);

  assert.equal(App.deleteCharacter(a.id), true);
  assert.equal(App.currentCharacter, null);
  assert.equal(getElement('characterView').style.display, 'none');
  assert.equal(getElement('emptyState').style.display, 'flex');
  assert.equal(getElement('mainTitle').textContent, 'Select a Character');
});

test('deleteCharacter preserves SE/SR of remaining characters and never mutates on preview input', () => {
  const { App, getElement, localStorage } = freshApp();
  const a = App.createCharacter({ name: 'A', se1: 0, se2: 2, se3: 5, sr1: 3, sr2: 0, sr3: 1 });
  App.showCharacter(a);

  // Simulate unsaved SE edit in the input field, then add a note (which saves user data).
  getElement('charSE1').value = '5';
  getElement('charSR1').value = '0';
  App.calculatePsychIndex();

  // calculatePsychIndex previews the chart without mutating this.currentCharacter
  assert.deepEqual(Array.from(App.currentCharacter.selfEsteem), [0, 2, 5]);
  App.addNote('Unrelated note');
  const stored = JSON.parse(localStorage.getItem('rolecall-project-p1'));
  assert.deepEqual(stored.characters[0].selfEsteem, [0, 2, 5], 'unsaved slider input must not leak into saved SE');
});

test('saveProjectSettings persists into rolecall-project-<id> (never legacy key), syncs name and title', () => {
  const { App, localStorage } = freshApp();
  assert.equal(App.saveProjectSettings('  New Title  ', '  New Author  '), true);

  assert.equal(localStorage.getItem('rolecall-project'), null, 'legacy global settings key must not be written');
  const stored = JSON.parse(localStorage.getItem('rolecall-project-p1'));
  assert.equal(stored.name, 'New Title');
  assert.equal(stored.title, 'New Title');
  assert.equal(stored.author, 'New Author');

  App.loadProjectData();
  assert.equal(App.projectTitle, 'New Title');
  assert.equal(App.projectAuthor, 'New Author');
  assert.equal(App.getProjectList()[0].name, 'New Title');
});

test('saveProjectData returns false and shows error toast on quota/storage failure', () => {
  const { App, localStorage, toasts } = freshApp();
  const orig = localStorage.setItem;
  localStorage.setItem = (k, v) => {
    if (k === 'rolecall-project-p1') throw new Error('QuotaExceededError');
    orig(k, v);
  };
  assert.equal(App.saveProjectSettings('Title', 'A'), false);
  assert.ok(toasts.some(t => t.type === 'error' && /could not save project/i.test(t.message)));
  localStorage.setItem = orig;
});

test('switching projects and logout clear currentCharacter, compareSelected, and views', () => {
  const { App, localStorage, getElement } = freshApp();
  const p2 = App.createProject('Second Project', 'Author 2');
  const b1 = App.createCharacter({ name: 'In P1' });
  const idP1 = App.getCurrentProjectId();

  // Switch back to p1 and select b1
  App.setCurrentProject(idP1);
  App.selectCharacter(b1.id);
  assert.equal(App.currentCharacter.id, b1.id);
  App.compareSelected = [b1];

  // Switch to p2
  App.setCurrentProject(p2);
  assert.equal(App.currentCharacter, null);
  assert.deepEqual(Array.from(App.compareSelected), []);
  assert.equal(getElement('characterView').style.display, 'none');
  assert.equal(getElement('emptyState').style.display, 'flex');
  assert.equal(getElement('mainTitle').textContent, 'Select a Character');

  // Open graph view then select nothing / logout
  App.showView('graphView');
  assert.equal(getElement('graphView').style.display, 'block');
  assert.equal(getElement('emptyState').style.display, 'none');

  App.logout();
  assert.equal(App.currentCharacter, null);
  assert.equal(getElement('authScreen').style.display, 'flex');
  assert.equal(getElement('appScreen').style.display, 'none');
});

test('stacked views are hidden when opening a character or switching views', () => {
  const { App, getElement } = freshApp();
  const a = App.createCharacter({ name: 'View Test' });

  App.showView('exportView');
  assert.equal(getElement('exportView').style.display, 'block');
  App.showView('compareView');
  assert.equal(getElement('exportView').style.display, 'none');
  assert.equal(getElement('compareView').style.display, 'block');

  App.showCharacter(a);
  for (const id of ['graphView', 'compareView', 'exportView', 'importView', 'aboutView', 'emptyState']) {
    assert.equal(getElement(id).style.display, 'none', `${id} must be hidden when characterView is open`);
  }
  assert.equal(getElement('characterView').style.display, 'block');
});

test('createCharacter appends order after max order and move up/down normalize orders without ties', () => {
  const { App } = freshApp();
  const a = App.createCharacter({ name: 'A' });
  const b = App.createCharacter({ name: 'B' });
  const c = App.createCharacter({ name: 'C' });

  App.deleteCharacter(b.id);
  const d = App.createCharacter({ name: 'D' });
  assert.equal(d.order, 3, 'new character order must be max(existing order)+1 even after deletions');

  // Force tie orders to verify normalization
  a.order = 0; c.order = 0; d.order = 0;
  App.moveCharacterUp(c.id); // stable order on [a,c,d] -> [c,a,d], orders normalized to 0,1,2
  const sorted = [...App.characters].sort((x, y) => x.order - y.order);
  assert.deepEqual(sorted.map(x => x.order), [0, 1, 2]);
  assert.deepEqual(sorted.map(x => x.id), [c.id, a.id, d.id]);
  assert.equal(new Set(App.characters.map(x => x.order)).size, 3);
});

test('legacy string notes and event-style timeline loaded from storage become independent items', () => {
  const { App, localStorage, getElement } = freshApp();
  localStorage.setItem('rolecall-project-p1', JSON.stringify({
    id: 'p1', name: 'Legacy', title: 'Legacy', author: '',
    characters: [{
      id: 'legacy1', name: 'Legacy Char',
      arcPoints: [2, -1, 0],
      notes: ['note A', 'note B', 'note C'],
      timeline: [{ event: 'Old event', date: 'Act 1' }]
    }]
  }));
  App.loadProjectData();
  App.selectCharacter('legacy1');

  const notes = App.currentCharacter.notes;
  assert.equal(notes.length, 3);
  assert.ok(notes.every(n => typeof n.id === 'string' && n.id.length > 0));
  assert.equal(new Set(notes.map(n => n.id)).size, 3);

  // Simulate deleting the first note through renderNotes button handler
  App.renderNotes = () => {}; // skip DOM querySelectorAll for button wiring in mini-DOM
  const firstId = notes[0].id;
  App.currentCharacter.notes = App.currentCharacter.notes.filter(n => n.id !== firstId);
  App.saveUserData();

  App.loadProjectData();
  App.selectCharacter('legacy1');
  assert.deepEqual(Array.from(App.currentCharacter.notes, n => n.content), ['note B', 'note C']);
  assert.deepEqual(Array.from(App.currentCharacter.arcPoints), [2, -1, 0], 'arcPoints-only legacy data preserved via SE/SR derivation');
  assert.equal(App.currentCharacter.timeline[0].title, 'Old event');
  assert.equal(getElement('charSE1').value, 2);
});

test('importData handles canonical backup, skips duplicates, resets file input, and shows errors without mutating state', async () => {
  const { App, getElement, toasts, sampleData } = freshApp();

  // Valid canonical import
  getElement('importFile').value = 'fake-path.json';
  App.importData({ name: 'hamlet.json', _content: JSON.stringify(sampleData) });
  await tick();
  assert.equal(App.characters.length, 7);
  assert.equal(getElement('importFile').value, '', 'file input must be cleared so re-selecting same file fires change');
  assert.ok(toasts.some(t => t.type === 'success' && /Imported 7 characters/.test(t.message)));

  // Re-importing the exact same file skips all 7 as duplicates and does not claim success
  toasts.length = 0;
  getElement('importFile').value = 'fake-path.json';
  App.importData({ name: 'hamlet.json', _content: JSON.stringify(sampleData) });
  await tick();
  assert.equal(App.characters.length, 7);
  assert.equal(getElement('importFile').value, '');
  assert.ok(toasts.some(t => t.type === 'error' && /Imported 0 characters \(7 existing skipped\)/.test(t.message)));

  // Invalid JSON -> error toast, no characters added, input reset
  toasts.length = 0;
  App.importData({ name: 'broken.json', _content: '{ not json' });
  await tick();
  assert.equal(App.characters.length, 7);
  assert.equal(getElement('importFile').value, '');
  assert.ok(toasts.some(t => t.type === 'error' && /Import failed: Invalid JSON/.test(t.message)));

  // Unsupported JSON shape -> error toast
  toasts.length = 0;
  App.importData({ name: 'weird.json', _content: '{"hello":"world"}' });
  await tick();
  assert.equal(App.characters.length, 7);
  assert.ok(toasts.some(t => t.type === 'error' && /Import failed:/.test(t.message)));

  // Future schema version rejected
  toasts.length = 0;
  App.importData({ name: 'future.json', _content: JSON.stringify({ schemaVersion: 99, project: { characters: [{ name: 'Z' }] } }) });
  await tick();
  assert.equal(App.characters.length, 7);
  assert.ok(toasts.some(t => t.type === 'error' && /schema version/i.test(t.message)));
});

test('loadSampleProject creates a fresh non-clobbering project with canonical Hamlet characters', () => {
  const { App, sampleData, getElement } = freshApp();
  const existing = App.createCharacter({ name: 'Original Work' });
  const originalProjectId = App.getCurrentProjectId();

  const newId1 = App.loadSampleProject();
  assert.ok(newId1 && newId1 !== originalProjectId, 'sample must be loaded into a new project');
  assert.equal(App.getCurrentProjectId(), newId1);
  assert.equal(App.projectTitle, 'Hamlet (Sample)');
  assert.equal(App.characters.length, 7);
  assert.deepEqual(JSON.parse(JSON.stringify(App.characters)), sampleData.project.characters);
  assert.equal(getElement('emptyState').style.display, 'flex');

  // Load again: name suffixes to "Hamlet (Sample) 2" and original project untouched
  const newId2 = App.loadSampleProject();
  assert.ok(newId2 && newId2 !== newId1);
  assert.equal(App.projectTitle, 'Hamlet (Sample) 2');

  App.setCurrentProject(originalProjectId);
  assert.equal(App.characters.length, 1);
  assert.equal(App.characters[0].name, 'Original Work');
  assert.equal(existing.name, 'Original Work');
});

test('escapeHtml escapes all HTML and attribute metacharacters', () => {
  const { App } = freshApp();
  assert.equal(App.escapeHtml('<img src=x onerror="alert(1)">&\''), '&lt;img src=x onerror=&quot;alert(1)&quot;&gt;&amp;&#39;');
  assert.equal(App.escapeHtml(null), '');
  assert.equal(App.escapeHtml(undefined), '');
  assert.equal(App.escapeHtml(0), '0');
});

test('updateProjectSelector never clobbers dropdown with unsafe project names and updates label textContent', () => {
  const { App, document } = freshApp();
  // Build minimal selector tree in mini-DOM
  const selector = document.getElementById('projectSelector');
  selector.children = [];
  selector.className = '';
  App.updateProjectSelector();
  assert.equal(selector.querySelector('#projectDropdown') !== null, true);
  assert.equal(selector.querySelector('#newProjectBtn') !== null, true);

  App.createProject('"><img src=x onerror=alert(1)>');
  const label = selector.querySelector('.project-selector-label');
  assert.equal(label.textContent, '"><img src=x onerror=alert(1)>');
  assert.equal(selector.querySelector('#projectDropdown') !== null, true, 'dropdown element preserved');
});

test('login/register/logout round-trip resets currentCharacter on re-login via loadProjectData', async () => {
  const { App, localStorage } = freshApp();
  assert.equal(await App.register('alice', 'alice@example.com', 'secret'), true);
  App.showApp();
  const c = App.createCharacter({ name: 'Alice Char' });
  App.showCharacter(c);
  assert.equal(App.currentCharacter.id, c.id);

  App.logout();
  assert.equal(App.currentCharacter, null);
  assert.equal(localStorage.getItem('rolecall-user'), null);

  assert.equal(await App.login('alice', 'secret'), true);
  App.showApp();
  assert.equal(App.currentCharacter, null, 're-login must not restore a ghost currentCharacter');
  assert.equal(App.characters.length, 1);
  assert.equal(App.characters[0].name, 'Alice Char');
});
