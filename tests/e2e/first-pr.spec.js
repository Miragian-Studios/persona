'use strict';

const path = require('node:path');
const fs = require('node:fs');
const { test, expect } = require('@playwright/test');
const { pathToFileURL } = require('node:url');

const REPO_ROOT = path.resolve(__dirname, '..', '..');
const APP_URL = pathToFileURL(path.join(REPO_ROOT, 'index.html')).href;
const DEMO_JSON_PATH = path.join(REPO_ROOT, 'demo-hamlet.json');

const ALL_VIEWS = ['characterView', 'graphView', 'compareView', 'exportView', 'importView', 'aboutView', 'emptyState'];

function escapeRegExp(s) {
  return s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
}

async function openApp(page) {
  await page.goto(APP_URL);
  await expect(page.locator('#authScreen')).toBeVisible();
}

async function registerUser(page, username = 'writer', password = 'pass1234', email = `${username}@example.com`) {
  await openApp(page);
  await page.click('.auth-tab[data-tab="register"]');
  await page.fill('#regUsername', username);
  await page.fill('#regEmail', email);
  await page.fill('#regPassword', password);
  await page.click('#registerForm button[type="submit"]');
  await expect(page.locator('#appScreen')).toBeVisible();
  await expect(page.locator('#authScreen')).toBeHidden();
}

async function loginUser(page, username = 'writer', password = 'pass1234') {
  await page.click('.auth-tab[data-tab="login"]');
  await page.fill('#loginUsername', username);
  await page.fill('#loginPassword', password);
  await page.click('#loginForm button[type="submit"]');
  await expect(page.locator('#appScreen')).toBeVisible();
}

async function addCharacter(page, fields) {
  await page.click('#addCharacterBtnHeader');
  await expect(page.locator('#characterModal')).toBeVisible();
  await page.fill('#modalCharName', fields.name);
  if (fields.backstory !== undefined) await page.fill('#modalCharBackstory', fields.backstory);
  for (const key of ['se1', 'se2', 'se3', 'sr1', 'sr2', 'sr3']) {
    if (fields[key] !== undefined) await page.fill(`#modalChar${key.toUpperCase()}`, String(fields[key]));
  }
  await page.click('#characterForm button[type="submit"]');
  await expect(page.locator('#characterModal')).toBeHidden();
  await expect(page.locator('#characterView')).toBeVisible();
  await expect(page.locator('#mainTitle')).toHaveText(fields.name.trim());
}

async function selectCharacterFromSidebar(page, name) {
  const item = page.locator('#characterList .character-item').filter({
    has: page.locator('.character-item-name', { hasText: new RegExp(`^${escapeRegExp(name)}$`) })
  });
  await expect(item).toHaveCount(1);
  await item.locator('.character-item-name').click();
  await expect(page.locator('#characterView')).toBeVisible();
  await expect(page.locator('#mainTitle')).toHaveText(name);
}

async function openProjectDropdown(page) {
  const selector = page.locator('#projectSelector');
  const isOpen = await selector.evaluate(el => el.classList.contains('open'));
  if (!isOpen) {
    await page.click('#projectSelector .project-selector-label');
  }
  await expect(page.locator('#projectDropdown')).toBeVisible();
}

async function switchProjectViaUi(page, name) {
  await openProjectDropdown(page);
  const item = page.locator('#projectList .project-item').filter({
    has: page.locator('.project-item-name', { hasText: new RegExp(`^${escapeRegExp(name)}$`) })
  });
  await expect(item).toHaveCount(1);
  await item.locator('.project-item-name').click();
  await expect(page.locator('#projectTitle')).toHaveText(name);
  await expect(page.locator('#projectSelector')).not.toHaveClass(/open/);
}

async function createProjectViaUi(page, name) {
  await openProjectDropdown(page);
  await page.click('#newProjectBtn');
  await expect(page.locator('#newProjectModal')).toBeVisible();
  await page.fill('#newProjectName', name);
  await page.click('#newProjectForm button[type="submit"]');
  await expect(page.locator('#newProjectModal')).toBeHidden();
  await expect(page.locator('#projectTitle')).toHaveText(name.trim());
}

async function importFile(page, filePayload) {
  await page.click('#importBtn');
  await expect(page.locator('#importView')).toBeVisible();
  await page.setInputFiles('#importFile', filePayload);
}

async function currentProjectStorage(page) {
  return page.evaluate(() => {
    const pid = localStorage.getItem('rolecall-current-project');
    return JSON.parse(localStorage.getItem('rolecall-project-' + pid));
  });
}

test.describe('Persona first PR regression suite (file://)', () => {
  let pageErrors;

  test.beforeEach(async ({ page }) => {
    pageErrors = [];
    page.on('pageerror', err => pageErrors.push(err.message));
  });

  test.afterEach(async () => {
    expect(pageErrors).toEqual([]);
  });

  test('1. auth, per-project settings, reload persistence, ghost currentCharacter reset on project switch and relogin', async ({ page }) => {
    await registerUser(page);

    // Save settings into the per-project key (never legacy rolecall-project)
    await page.click('#settingsBtn');
    await expect(page.locator('#settingsModal')).toBeVisible();
    await page.fill('#settingsProjectTitle', 'Play One');
    await page.fill('#settingsProjectAuthor', 'Writer One');
    await page.click('#settingsForm button[type="submit"]');
    await expect(page.locator('#settingsModal')).toBeHidden();
    await expect(page.locator('#projectTitle')).toHaveText('Play One');

    const legacyKey = await page.evaluate(() => localStorage.getItem('rolecall-project'));
    expect(legacyKey).toBeNull();

    const p1 = await currentProjectStorage(page);
    expect(p1.name).toBe('Play One');
    expect(p1.title).toBe('Play One');
    expect(p1.author).toBe('Writer One');

    await addCharacter(page, { name: 'Hero A', se1: 3, sr1: 1 });
    await page.fill('#charBackstory', 'Unsaved draft that should not auto-save');
    await page.click('#saveCharacterBtn');
    await expect(page.locator('#toast')).toHaveText('Changes saved');
    await expect(page.locator('#toast')).toHaveClass(/success/);

    // Create second project via project selector dropdown
    await createProjectViaUi(page, 'Play Two');
    await expect(page.locator('#emptyState')).toBeVisible();
    await expect(page.locator('#characterView')).toBeHidden();
    await expect(page.locator('#mainTitle')).toHaveText('Select a Character');

    // Play Two has its own settings, not Play One's author
    await page.click('#settingsBtn');
    await expect(page.locator('#settingsProjectTitle')).toHaveValue('Play Two');
    await expect(page.locator('#settingsProjectAuthor')).toHaveValue('');
    await page.fill('#settingsProjectAuthor', 'Writer Two');
    await page.click('#settingsForm button[type="submit"]');
    await expect(page.locator('#settingsModal')).toBeHidden();

    // Switch to Play Two first by selecting a character in Play Two, then switching to Play One
    await addCharacter(page, { name: 'Hero B' });
    await selectCharacterFromSidebar(page, 'Hero B');
    await switchProjectViaUi(page, 'Play One');

    // Ghost currentCharacter check: characterView must not remain open on Play One or Play Two selection
    await expect(page.locator('#emptyState')).toBeVisible();
    await expect(page.locator('#characterView')).toBeHidden();
    await expect(page.locator('#mainTitle')).toHaveText('Select a Character');
    expect(await page.evaluate(() => App.currentCharacter)).toBeNull();
    await expect(page.locator('#projectTitle')).toHaveText('Play One');

    // Play One settings survived and are independent of Play Two
    await page.click('#settingsBtn');
    await expect(page.locator('#settingsProjectTitle')).toHaveValue('Play One');
    await expect(page.locator('#settingsProjectAuthor')).toHaveValue('Writer One');
    await page.click('#cancelSettings');

    // Full page reload: settings and characters persist from rolecall-project-<id>
    await page.reload();
    await expect(page.locator('#appScreen')).toBeVisible();
    await expect(page.locator('#projectTitle')).toHaveText('Play One');
    await expect(page.locator('#emptyState')).toBeVisible();
    await expect(page.locator('#characterList')).toContainText('Hero A');

    // Logout and log back in: currentCharacter stays cleared, data intact
    await selectCharacterFromSidebar(page, 'Hero A');
    await expect(page.locator('#mainTitle')).toHaveText('Hero A');
    await page.click('#logoutBtn');
    await expect(page.locator('#authScreen')).toBeVisible();
    await expect(page.locator('#appScreen')).toBeHidden();
    await expect(page.locator('#characterView')).toBeHidden();

    await loginUser(page, 'writer');
    await expect(page.locator('#emptyState')).toBeVisible();
    await expect(page.locator('#characterView')).toBeHidden();
    expect(await page.evaluate(() => App.currentCharacter)).toBeNull();
    await expect(page.locator('#characterList')).toContainText('Hero A');
  });

  test('2. delete modal open/cancel/close/confirm + relationship and compare cleanup + surviving current view stays open', async ({ page }) => {
    await registerUser(page);
    await addCharacter(page, { name: 'Alpha' });
    await addCharacter(page, { name: 'Beta' });
    await addCharacter(page, { name: 'Gamma' });

    // Alpha -> Beta relationship
    await selectCharacterFromSidebar(page, 'Alpha');
    await page.click('.tab[data-tab="relationships"]');
    await page.click('#addRelationshipBtn');
    await page.selectOption('#relationshipTarget', { label: 'Beta' });
    await page.fill('#relationshipType', 'rival');
    await page.fill('#relationshipDesc', 'Act 2 duel setup');
    await page.click('#relationshipForm button[type="submit"]');
    await expect(page.locator('#relationshipModal')).toBeHidden();
    await expect(page.locator('#relationshipsList')).toContainText('Beta - rival');

    // Gamma -> Alpha relationship
    await selectCharacterFromSidebar(page, 'Gamma');
    await page.click('.tab[data-tab="relationships"]');
    await page.click('#addRelationshipBtn');
    await page.selectOption('#relationshipTarget', { label: 'Alpha' });
    await page.fill('#relationshipType', 'enemy');
    await page.click('#relationshipForm button[type="submit"]');
    await expect(page.locator('#relationshipModal')).toBeHidden();

    // Select Alpha and Beta in Compare Arcs
    await page.click('#compareBtn');
    await expect(page.locator('#compareView')).toBeVisible();
    await expect(page.locator('#compareChartContainer label.compare-checkbox')).toHaveCount(3);
    await page.locator('#compareChartContainer label.compare-checkbox').nth(0).click();
    await page.locator('#compareChartContainer label.compare-checkbox').nth(1).click();
    expect(await page.evaluate(() => App.compareSelected.length)).toBe(2);

    // Select Alpha again (must hide compareView and show characterView)
    await selectCharacterFromSidebar(page, 'Alpha');
    await expect(page.locator('#compareView')).toBeHidden();
    const alphaId = await page.evaluate(() => App.currentCharacter.id);

    // Cancel keeps Alpha
    await page.click('.tab[data-tab="details"]');
    await page.click('#deleteCharacterBtn');
    await expect(page.locator('#deleteModal')).toBeVisible();
    await expect(page.locator('#deleteModalMessage')).toContainText('Alpha');
    await page.click('#cancelDelete');
    await expect(page.locator('#deleteModal')).toBeHidden();
    await expect(page.locator('#characterList')).toContainText('Alpha');

    // X close keeps Alpha
    await page.click('#deleteCharacterBtn');
    await expect(page.locator('#deleteModal')).toBeVisible();
    await page.click('#closeDeleteModal');
    await expect(page.locator('#deleteModal')).toBeHidden();
    await expect(page.locator('#characterList')).toContainText('Alpha');

    // Confirm deletes Alpha and cleans incoming relationships + compareSelected
    await page.click('#deleteCharacterBtn');
    await expect(page.locator('#deleteModal')).toBeVisible();
    await page.click('#confirmDelete');
    await expect(page.locator('#deleteModal')).toBeHidden();
    await expect(page.locator('#toast')).toHaveText('Character deleted');
    await expect(page.locator('#toast')).toHaveClass(/success/);
    await expect(page.locator('#characterList .character-item')).toHaveCount(2);
    await expect(page.locator('#emptyState')).toBeVisible();
    await expect(page.locator('#characterView')).toBeHidden();
    expect(await page.evaluate(() => App.currentCharacter)).toBeNull();

    const stored = await currentProjectStorage(page);
    expect(stored.characters.map(c => c.name).sort()).toEqual(['Beta', 'Gamma']);
    for (const c of stored.characters) {
      expect(c.relationships.every(r => r.targetId !== alphaId)).toBe(true);
    }
    const compareIds = await page.evaluate(() => App.compareSelected.map(c => c.id));
    expect(compareIds).not.toContain(alphaId);
    expect(compareIds.length).toBe(1);

    // Delete a non-current character via deleteCharacter(): current character's view stays open
    await selectCharacterFromSidebar(page, 'Gamma');
    const betaId = stored.characters.find(c => c.name === 'Beta').id;
    expect(await page.evaluate(id => App.deleteCharacter(id), betaId)).toBe(true);
    await expect(page.locator('#characterView')).toBeVisible();
    await expect(page.locator('#mainTitle')).toHaveText('Gamma');
    await expect(page.locator('#characterList .character-item')).toHaveCount(1);
  });

  test('3. relationship description persists across reload and renders; duplicate fails cleanly without false toast', async ({ page }) => {
    await registerUser(page);
    await addCharacter(page, { name: 'Romeo' });
    await addCharacter(page, { name: 'Juliet' });

    await selectCharacterFromSidebar(page, 'Romeo');
    await page.click('.tab[data-tab="relationships"]');
    await expect(page.locator('#tabRelationships')).toBeVisible();

    await page.click('#addRelationshipBtn');
    await expect(page.locator('#relationshipModal')).toBeVisible();
    await expect(page.locator('#relationshipDesc')).toHaveValue('');
    await page.selectOption('#relationshipTarget', { label: 'Juliet' });
    await page.fill('#relationshipType', 'lover');
    await page.fill('#relationshipDesc', 'Met at the Capulet feast; star-crossed');
    await page.click('#relationshipForm button[type="submit"]');

    await expect(page.locator('#relationshipModal')).toBeHidden();
    await expect(page.locator('#toast')).toHaveText('Relationship added');
    await expect(page.locator('#toast')).toHaveClass(/success/);
    await expect(page.locator('#relationshipsList .relationship-desc')).toHaveText('Met at the Capulet feast; star-crossed');
    await expect(page.locator('#relationshipsList')).toContainText('Juliet - lover');

    const romeoMeta = page.locator('#characterList .character-item').filter({ hasText: 'Romeo' }).locator('.character-item-meta');
    await expect(romeoMeta).toHaveText('1 relationships');

    // Reload and confirm persistence
    await page.reload();
    await expect(page.locator('#appScreen')).toBeVisible();
    await selectCharacterFromSidebar(page, 'Romeo');
    await page.click('.tab[data-tab="relationships"]');
    await expect(page.locator('#relationshipsList .relationship-desc')).toHaveText('Met at the Capulet feast; star-crossed');

    // Duplicate add must fail: modal stays open, error toast, no 'Relationship added' success toast
    await page.click('#addRelationshipBtn');
    await expect(page.locator('#relationshipModal')).toBeVisible();
    await page.selectOption('#relationshipTarget', { label: 'Juliet' });
    await page.fill('#relationshipType', 'rival');
    await page.fill('#relationshipDesc', 'Should not overwrite');
    await page.click('#relationshipForm button[type="submit"]');

    await expect(page.locator('#relationshipModal')).toBeVisible();
    await expect(page.locator('#toast')).toHaveClass(/error/);
    await expect(page.locator('#toast')).toContainText('already exists');

    // Verify original relationship untouched (type and desc preserved, still length 1)
    await page.click('#cancelRelationshipModal');
    await expect(page.locator('#relationshipModal')).toBeHidden();
    await expect(page.locator('#relationshipsList .relationship-tag')).toHaveCount(1);
    await expect(page.locator('#relationshipsList')).toContainText('lover');
    await expect(page.locator('#relationshipsList .relationship-desc')).toHaveText('Met at the Capulet feast; star-crossed');

    // Reverse link on Juliet has the description too
    await selectCharacterFromSidebar(page, 'Juliet');
    await page.click('.tab[data-tab="relationships"]');
    await expect(page.locator('#relationshipsList')).toContainText('Romeo - lover');
    await expect(page.locator('#relationshipsList .relationship-desc')).toHaveText('Met at the Capulet feast; star-crossed');

    // Remove relationship persists immediately
    await page.click('#relationshipsList button[title="Remove"]');
    await expect(page.locator('#relationshipsList .relationship-tag')).toHaveCount(0);
    await page.reload();
    await expect(page.locator('#appScreen')).toBeVisible();
    await selectCharacterFromSidebar(page, 'Juliet');
    await page.click('.tab[data-tab="relationships"]');
    await expect(page.locator('#relationshipsList .relationship-tag')).toHaveCount(0);
  });

  test('4. exportJson and Manage Projects exportProject round-trip + same-file re-import + ID collision safety', async ({ page }, testInfo) => {
    await registerUser(page);
    await page.click('#settingsBtn');
    await page.fill('#settingsProjectTitle', 'My Story');
    await page.fill('#settingsProjectAuthor', 'Jane Doe');
    await page.click('#settingsForm button[type="submit"]');
    await expect(page.locator('#settingsModal')).toBeHidden();

    await addCharacter(page, { name: 'Hero', backstory: 'Comma, quote " and\nnewline', se1: 0, se2: 4, se3: 2, sr1: 0, sr2: 1, sr3: 5 });
    await addCharacter(page, { name: 'Villain', se1: 5, sr1: 0 });

    await selectCharacterFromSidebar(page, 'Hero');
    await page.click('.tab[data-tab="relationships"]');
    await page.click('#addRelationshipBtn');
    await page.selectOption('#relationshipTarget', { label: 'Villain' });
    await page.fill('#relationshipType', 'nemesis');
    await page.fill('#relationshipDesc', 'Sibling rivalry');
    await page.click('#relationshipForm button[type="submit"]');
    await expect(page.locator('#relationshipModal')).toBeHidden();

    await page.click('.tab[data-tab="timeline"]');
    await page.click('#addTimelineEventBtn');
    await page.fill('#timelineDate', 'Act 1');
    await page.fill('#timelineTitle', 'The beginning');
    await page.fill('#timelineDesc', 'Where it starts');
    await page.click('#timelineForm button[type="submit"]');
    await expect(page.locator('#timelineModal')).toBeHidden();

    await page.click('.tab[data-tab="notes"]');
    await page.fill('#newNoteInput', 'First note');
    await page.click('#addNoteBtn');
    await expect(page.locator('#notesList')).toContainText('First note');

    // Export via Export view
    await page.click('#exportBtn');
    const [dl1] = await Promise.all([
      page.waitForEvent('download'),
      page.click('#exportJsonBtn')
    ]);
    expect(dl1.suggestedFilename()).toBe('my-story-backup.json');
    const backupPath = testInfo.outputPath('my-story-backup.json');
    await dl1.saveAs(backupPath);
    const backup1 = JSON.parse(fs.readFileSync(backupPath, 'utf8'));
    expect(backup1.schemaVersion).toBe(1);
    expect(backup1.app).toBe('persona');
    expect(backup1.project.name).toBe('My Story');
    expect(backup1.project.author).toBe('Jane Doe');
    expect(backup1.project.characters).toHaveLength(2);

    // Export via Manage Projects -> Export produces same backup schema and filename
    await openProjectDropdown(page);
    await page.click('#manageProjectsBtn');
    await expect(page.locator('#projectModal')).toBeVisible();
    const [dl2] = await Promise.all([
      page.waitForEvent('download'),
      page.locator('#projectManageList .export-project-btn').first().click()
    ]);
    expect(dl2.suggestedFilename()).toBe('my-story-backup.json');
    const managePath = testInfo.outputPath('manage-backup.json');
    await dl2.saveAs(managePath);
    const backup2 = JSON.parse(fs.readFileSync(managePath, 'utf8'));
    expect(backup2.schemaVersion).toBe(1);
    expect(backup2.project).toEqual(backup1.project);
    await page.click('#cancelProjectModal');

    // Import into a fresh project
    await createProjectViaUi(page, 'Restored Project');
    await importFile(page, backupPath);
    await expect(page.locator('#toast')).toHaveClass(/success/);
    await expect(page.locator('#toast')).toContainText('Imported 2 characters');
    await expect(page.locator('#characterList .character-item')).toHaveCount(2);

    // Verify canonical round-trip details (SE=0 preserved, desc, timeline, notes)
    await selectCharacterFromSidebar(page, 'Hero');
    await expect(page.locator('#charSE1')).toHaveValue('0');
    await expect(page.locator('#charSE2')).toHaveValue('4');
    await expect(page.locator('#charSR3')).toHaveValue('5');
    await expect(page.locator('#charBackstory')).toHaveValue('Comma, quote " and\nnewline');
    await page.click('.tab[data-tab="relationships"]');
    await expect(page.locator('#relationshipsList .relationship-desc')).toHaveText('Sibling rivalry');
    await page.click('.tab[data-tab="timeline"]');
    await expect(page.locator('#timelineList')).toContainText('The beginning');
    await expect(page.locator('#timelineList')).toContainText('Where it starts');
    await page.click('.tab[data-tab="notes"]');
    await expect(page.locator('#notesList')).toContainText('First note');

    // Same-file re-import: input was reset so change fires again, all skipped as duplicates
    await page.click('#importBtn');
    await page.setInputFiles('#importFile', backupPath);
    await expect(page.locator('#toast')).toContainText('Imported 0 characters (2 existing skipped)');
    await expect(page.locator('#toast')).toHaveClass(/error/);
    await expect(page.locator('#characterList .character-item')).toHaveCount(2);
    expect(await page.locator('#importFile').inputValue()).toBe('');

    // Import into project that already has a character named "Hero" with a different ID:
    // Hero skipped, Villain added, Villain's link remapped to existing Hero ID.
    await createProjectViaUi(page, 'Collision Test');
    await addCharacter(page, { name: 'Hero', se1: 1, sr1: 1 });
    const existingHeroId = await page.evaluate(() => App.characters[0].id);
    await importFile(page, backupPath);
    await expect(page.locator('#toast')).toContainText('Imported 1 character (1 existing skipped)');
    await expect(page.locator('#characterList .character-item')).toHaveCount(2);

    const collisionData = await currentProjectStorage(page);
    const heroCount = collisionData.characters.filter(c => c.name === 'Hero').length;
    expect(heroCount).toBe(1);
    const existingHero = collisionData.characters.find(c => c.id === existingHeroId);
    expect(existingHero.selfEsteem).toEqual([1, 0, 0]);
    const importedVillain = collisionData.characters.find(c => c.name === 'Villain');
    expect(importedVillain.relationships).toHaveLength(1);
    expect(importedVillain.relationships[0].targetId).toBe(existingHeroId);
  });

  test('5. CSV export -> CSV import round-trip and canonical demo-hamlet.json import', async ({ page }, testInfo) => {
    await registerUser(page);
    await addCharacter(page, { name: 'Zero Hero', backstory: 'Comma, "quote", newline\nend', se1: 0, se2: 0, se3: 0, sr1: 0, sr2: 0, sr3: 0 });
    await addCharacter(page, { name: 'Target "Two"', se1: 1, se2: 2, se3: 3, sr1: 3, sr2: 2, sr3: 1 });

    await selectCharacterFromSidebar(page, 'Zero Hero');
    await page.click('.tab[data-tab="relationships"]');
    await page.click('#addRelationshipBtn');
    await page.selectOption('#relationshipTarget', { label: 'Target "Two"' });
    await page.fill('#relationshipType', 'rival');
    await page.click('#relationshipForm button[type="submit"]');
    await expect(page.locator('#relationshipModal')).toBeHidden();

    await page.click('#exportBtn');
    const [dl] = await Promise.all([page.waitForEvent('download'), page.click('#exportCsvBtn')]);
    expect(dl.suggestedFilename()).toBe('my-first-project-characters.csv');
    const csvPath = testInfo.outputPath('roundtrip.csv');
    await dl.saveAs(csvPath);
    const csvText = fs.readFileSync(csvPath, 'utf8');
    const headerLine = csvText.split(/\r?\n/)[0];
    const headerNames = headerLine.split(',').map(h => h.replace(/^"|"$/g, ''));
    expect(headerNames).toEqual(['name', 'backstory', 'se1', 'se2', 'se3', 'sr1', 'sr2', 'sr3', 'psychIndex', 'arcPoints', 'relationships', 'notes']);
    expect(csvText).not.toContain('undefined');
    // Zero Hero row has psychIndex 0 and arcPoints 0;0;0 (never 50)
    expect(csvText).toContain('"0","0","0","0;0;0"');

    await createProjectViaUi(page, 'CSV Target');
    await importFile(page, csvPath);
    await expect(page.locator('#toast')).toHaveClass(/success/);
    await expect(page.locator('#toast')).toContainText('Imported 2 characters');
    await selectCharacterFromSidebar(page, 'Zero Hero');
    await expect(page.locator('#charSE1')).toHaveValue('0');
    await expect(page.locator('#charSR1')).toHaveValue('0');
    await expect(page.locator('#charBackstory')).toHaveValue('Comma, "quote", newline\nend');
    await page.click('.tab[data-tab="relationships"]');
    await expect(page.locator('#relationshipsList')).toContainText('Target "Two" - rival');

    // Now import repo's canonical demo-hamlet.json
    await createProjectViaUi(page, 'Hamlet Import');
    await importFile(page, DEMO_JSON_PATH);
    await expect(page.locator('#toast')).toHaveClass(/success/);
    await expect(page.locator('#toast')).toContainText('Imported 7 characters');
    await expect(page.locator('#characterList .character-item')).toHaveCount(7);

    await selectCharacterFromSidebar(page, 'Hamlet');
    await page.click('.tab[data-tab="details"]');
    await expect(page.locator('#charSE1')).toHaveValue('4');
    await expect(page.locator('#charSE2')).toHaveValue('2');
    await expect(page.locator('#charSE3')).toHaveValue('1');
    await page.click('#saveCharacterBtn');
    await expect(page.locator('#toast')).toHaveText('Changes saved');

    const storedHamlet = (await currentProjectStorage(page)).characters.find(c => c.name === 'Hamlet');
    expect(storedHamlet.selfEsteem).toEqual([4, 2, 1]);
    expect(storedHamlet.arcPoints).toEqual([0, 0, -1]);
    expect(storedHamlet.relationships.find(r => r.type === 'nephew-uncle')).toBeTruthy();

    await page.click('.tab[data-tab="timeline"]');
    await expect(page.locator('#timelineList')).toContainText('Father murdered by Claudius');

    await page.click('.tab[data-tab="notes"]');
    await expect(page.locator('#notesList .note-item')).toHaveCount(3);
    await page.locator('#notesList .note-item button').first().click();
    await expect(page.locator('#notesList .note-item')).toHaveCount(2);
    await page.reload();
    await expect(page.locator('#appScreen')).toBeVisible();
    await selectCharacterFromSidebar(page, 'Hamlet');
    await page.click('.tab[data-tab="notes"]');
    await expect(page.locator('#notesList .note-item')).toHaveCount(2);
  });

  test('6. Load Hamlet Sample button creates a new project and never clobbers existing work', async ({ page }) => {
    await registerUser(page);
    await expect(page.locator('#emptyState')).toBeVisible();
    await expect(page.locator('#loadSampleBtn')).toBeVisible();

    // Build existing work in default project, then reload so emptyState + sample button are visible
    await addCharacter(page, { name: 'Precious OC', backstory: 'Do not lose me' });
    await page.reload();
    await expect(page.locator('#emptyState')).toBeVisible();
    await expect(page.locator('#loadSampleBtn')).toBeVisible();

    await page.click('#loadSampleBtn');
    await expect(page.locator('#toast')).toHaveText('Loaded Hamlet sample as a new project');
    await expect(page.locator('#projectTitle')).toHaveText('Hamlet (Sample)');
    await expect(page.locator('#characterList .character-item')).toHaveCount(7);
    await expect(page.locator('#emptyState')).toBeVisible();
    expect(await page.evaluate(() => App.projectAuthor)).toBe('William Shakespeare');

    // Load a second time: gets a unique suffixed project name
    await page.reload();
    await expect(page.locator('#loadSampleBtn')).toBeVisible();
    await page.click('#loadSampleBtn');
    await expect(page.locator('#projectTitle')).toHaveText('Hamlet (Sample) 2');
    await expect(page.locator('#characterList .character-item')).toHaveCount(7);

    // Original project untouched
    await switchProjectViaUi(page, 'My First Project');
    await expect(page.locator('#characterList .character-item')).toHaveCount(1);
    await expect(page.locator('#characterList')).toContainText('Precious OC');
    await selectCharacterFromSidebar(page, 'Precious OC');
    await expect(page.locator('#charBackstory')).toHaveValue('Do not lose me');
  });

  test('7. views never stack; sidebar navigation, header buttons, and More menu all close other views and More menu itself', async ({ page }) => {
    await registerUser(page);
    await addCharacter(page, { name: 'View A' });
    await addCharacter(page, { name: 'View B' });

    const expectOnlyViewVisible = async (visibleId) => {
      for (const id of ALL_VIEWS) {
        const locator = page.locator(`#${id}`);
        if (id === visibleId) await expect(locator).toBeVisible();
        else await expect(locator).toBeHidden();
      }
    };

    await page.click('#graphViewBtn');
    await expectOnlyViewVisible('graphView');

    await selectCharacterFromSidebar(page, 'View A');
    await expectOnlyViewVisible('characterView');

    await page.click('#compareBtn');
    await expectOnlyViewVisible('compareView');

    await page.click('#exportBtn');
    await expectOnlyViewVisible('exportView');

    await page.click('#importBtn');
    await expectOnlyViewVisible('importView');

    await page.click('#aboutLink');
    await expectOnlyViewVisible('aboutView');

    // Mobile-only More menu: switch to narrow viewport to exercise it
    await page.setViewportSize({ width: 640, height: 800 });
    await expect(page.locator('#moreMenuBtn')).toBeVisible();

    // More menu item click opens target view AND closes More menu (not stuck open)
    await page.click('#moreMenuBtn button');
    await expect(page.locator('#moreMenu')).toBeVisible();
    await page.click('#moreMenu .more-menu-item[data-action="export"]');
    await expectOnlyViewVisible('exportView');
    await expect(page.locator('#moreMenu')).toBeHidden();

    // More menu -> graph -> select a character: graph view and More menu both close
    await page.click('#moreMenuBtn button');
    await expect(page.locator('#moreMenu')).toBeVisible();
    await page.click('#moreMenu .more-menu-item[data-action="graph"]');
    await expectOnlyViewVisible('graphView');
    await expect(page.locator('#moreMenu')).toBeHidden();
    await page.setViewportSize({ width: 1280, height: 800 });

    // Selecting a character from graph view hides graph view
    await page.click('#graphViewBtn');
    await expectOnlyViewVisible('graphView');
    await selectCharacterFromSidebar(page, 'View B');
    await expectOnlyViewVisible('characterView');
    await expect(page.locator('#mainTitle')).toHaveText('View B');
  });

  test('8. XSS safety: project names (incl. quotes in rename data-name) and malicious imported IDs/names/descs cannot execute', async ({ page }) => {
    await registerUser(page);

    const evilProjectName = '"><img src=x onerror="window.__xssProj=1">';
    await createProjectViaUi(page, evilProjectName);

    // Rename first project with a name containing quotes + tag to attack data-name attribute
    const quoteProjectName = 'Evil" data-evil="1" autofocus onfocus="window.__xssAttr=1" x="<img src=x onerror=window.__xssImg=1>';
    await createProjectViaUi(page, 'Rename Victim');
    await openProjectDropdown(page);
    await page.click('#manageProjectsBtn');
    await expect(page.locator('#projectModal')).toBeVisible();

    page.once('dialog', async dialog => {
      expect(dialog.type()).toBe('prompt');
      await dialog.accept(quoteProjectName);
    });
    await page.locator('#projectManageList .rename-project-btn').first().click();
    await expect(page.locator('#projectManageList')).toContainText(quoteProjectName);
    await page.click('#cancelProjectModal');

    // Open project dropdown to render project items
    await openProjectDropdown(page);
    expect(await page.locator('#projectSelector img, #projectList img, #projectManageList img').count()).toBe(0);
    await expect(page.locator('#projectSelector .project-selector-label')).toHaveText(quoteProjectName);
    expect(await page.evaluate(() => [window.__xssProj, window.__xssAttr, window.__xssImg])).toEqual([undefined, undefined, undefined]);

    // Malicious import: evil IDs, names, relationship types/descs
    const evilPayload = [
      {
        id: 'evil1',
        name: '<img src=x onerror="window.__xssCharName=1">',
        backstory: '<script>window.__xssBackstory=1</script>',
        relationships: []
      },
      {
        id: 'evil2',
        name: 'Linked Enemy',
        relationships: [
          { targetId: 'evil1', type: '"><img src=x onerror="window.__xssType=1">', desc: '<svg onload="window.__xssDesc=1">desc' },
          { targetId: 'x" autofocus onfocus="window.__xssIdAttr=1', type: 'bad-id-link' }
        ]
      }
    ];
    await importFile(page, {
      name: 'evil.json',
      mimeType: 'application/json',
      buffer: Buffer.from(JSON.stringify(evilPayload))
    });
    await expect(page.locator('#toast')).toContainText('Imported 2 characters');

    // Select the linked character and open relationships to render its type and desc
    await selectCharacterFromSidebar(page, 'Linked Enemy');
    await page.click('.tab[data-tab="relationships"]');
    await expect(page.locator('#relationshipsList')).toContainText('desc');

    // Add a note with HTML payload
    await page.click('.tab[data-tab="notes"]');
    await page.fill('#newNoteInput', '<img src=x onerror="window.__xssNote=1">');
    await page.click('#addNoteBtn');
    await expect(page.locator('#notesList')).toContainText('<img src=x onerror=');

    // Switch back to details and verify backstory rendered only inside input value
    await page.click('.tab[data-tab="details"]');

    expect(await page.locator('#characterList img, #relationshipsList img, #notesList img, #notesList svg, #relationshipsList svg').count()).toBe(0);

    const xssFlags = await page.evaluate(() => [
      window.__xssProj, window.__xssAttr, window.__xssImg, window.__xssCharName,
      window.__xssBackstory, window.__xssType, window.__xssDesc, window.__xssIdAttr, window.__xssNote
    ]);
    expect(xssFlags.every(v => v === undefined)).toBe(true);

    // Stored character IDs were replaced with safe fresh IDs on import
    const storedIds = (await currentProjectStorage(page)).characters.map(c => c.id);
    expect(storedIds).not.toContain('evil1');
    expect(storedIds).not.toContain('evil2');
    for (const id of storedIds) {
      expect(id).toMatch(/^[a-z0-9-]+$/i);
    }
  });

  test('9. invalid/unsupported imports surface error toasts, leave data unchanged, and reset file input', async ({ page }) => {
    await registerUser(page);
    await addCharacter(page, { name: 'Keep Me' });

    const cases = [
      { name: 'broken.json', content: '{ not valid json ', pattern: /Import failed: Invalid JSON/ },
      { name: 'shape.json', content: '{"foo":"bar"}', pattern: /Import failed:/ },
      { name: 'empty-array.json', content: '[]', pattern: /Import failed:/ },
      {
        name: 'future.json',
        content: JSON.stringify({ schemaVersion: 99, project: { name: 'F', characters: [{ name: 'Future' }] } }),
        pattern: /schema version/i
      },
      {
        name: 'bible.csv',
        content: 'Project Title,Author,Generated Date\r\n"P","A","12/30/2026"\r\n\r\nCharacter Name,Backstory\r\n"A","b"\r\n',
        pattern: /Character Bible CSV/
      },
      { name: 'noname.csv', content: 'backstory,se1\n"story",1\n', pattern: /missing a "name" column/ },
      { name: 'empty.csv', content: '', pattern: /CSV file is empty/ }
    ];

    for (const c of cases) {
      await importFile(page, {
        name: c.name,
        mimeType: c.name.endsWith('.csv') ? 'text/csv' : 'application/json',
        buffer: Buffer.from(c.content)
      });
      await expect(page.locator('#toast')).toHaveClass(/error/);
      await expect(page.locator('#toast')).toContainText(c.pattern);
      expect(await page.locator('#importFile').inputValue()).toBe('');
      await expect(page.locator('#characterList .character-item')).toHaveCount(1);
      await expect(page.locator('#characterList')).toContainText('Keep Me');
    }
  });
});
