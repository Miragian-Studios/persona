'use strict';

const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');
const crypto = require('node:crypto');

const REPO_ROOT = path.resolve(__dirname, '..', '..');
const INDEX_HTML_PATH = path.join(REPO_ROOT, 'index.html');
const DEMO_JSON_PATH = path.join(REPO_ROOT, 'demo-hamlet.json');

function readIndexHtml() {
  return fs.readFileSync(INDEX_HTML_PATH, 'utf8');
}

function extractInlineScript(html = readIndexHtml()) {
  const matches = [...html.matchAll(/^  <script>\n([\s\S]*?)^  <\/script>/gm)];
  if (matches.length !== 1) {
    throw new Error(`Expected exactly 1 inline <script> block, found ${matches.length}`);
  }
  return matches[0][1];
}

function extractEmbeddedSampleText(html = readIndexHtml()) {
  const match = html.match(/<script type="application\/json" id="hamletSampleData">([\s\S]*?)<\/script>/);
  if (!match) throw new Error('Missing #hamletSampleData script tag');
  return match[1];
}

function createLocalStorageStub() {
  const store = new Map();
  return {
    getItem(key) {
      key = String(key);
      return store.has(key) ? store.get(key) : null;
    },
    setItem(key, value) {
      store.set(String(key), String(value));
    },
    removeItem(key) {
      store.delete(String(key));
    },
    clear() {
      store.clear();
    },
    key(index) {
      return Array.from(store.keys())[index] ?? null;
    },
    get length() {
      return store.size;
    },
    _dump() {
      return Object.fromEntries(store.entries());
    }
  };
}

function createCanvasContext() {
  const noop = () => {};
  return new Proxy({}, {
    get(target, prop) {
      if (!(prop in target)) target[prop] = noop;
      return target[prop];
    },
    set(target, prop, value) {
      target[prop] = value;
      return true;
    }
  });
}

function matchesSelector(el, selector) {
  if (selector.startsWith('#')) return el.id === selector.slice(1);
  if (selector.startsWith('.')) {
    return String(el.className || '').split(/\s+/).includes(selector.slice(1));
  }
  return el.tagName === selector.toUpperCase();
}

function createMiniElement(tag = 'div') {
  const el = {
    tagName: String(tag).toUpperCase(),
    id: '',
    className: '',
    style: {},
    dataset: {},
    value: '',
    textContent: '',
    innerHTML: '',
    children: [],
    listeners: {},
    disabled: false,
    offsetWidth: 300,
    offsetHeight: 200,
    classList: {
      _set() {
        return new Set(String(el.className || '').split(/\s+/).filter(Boolean));
      },
      _sync(set) {
        el.className = Array.from(set).join(' ');
      },
      add(...names) {
        const s = this._set();
        names.forEach(n => s.add(n));
        this._sync(s);
      },
      remove(...names) {
        const s = this._set();
        names.forEach(n => s.delete(n));
        this._sync(s);
      },
      toggle(name, force) {
        const s = this._set();
        const next = force === undefined ? !s.has(name) : Boolean(force);
        if (next) s.add(name); else s.delete(name);
        this._sync(s);
        return next;
      },
      contains(name) {
        return this._set().has(name);
      }
    },
    appendChild(child) {
      this.children.push(child);
      return child;
    },
    setAttribute(name, value) {
      if (name === 'class') this.className = String(value);
      else if (name === 'id') this.id = String(value);
      else this[name] = String(value);
    },
    getAttribute(name) {
      return this[name] !== undefined ? this[name] : null;
    },
    addEventListener(type, fn) {
      if (!this.listeners[type]) this.listeners[type] = [];
      this.listeners[type].push(fn);
    },
    removeEventListener() {},
    dispatch(type, event = {}) {
      const fns = this.listeners[type] || [];
      for (const fn of fns) fn({ preventDefault() {}, stopPropagation() {}, target: el, ...event });
    },
    click() {},
    reset() {
      this.value = '';
    },
    getContext() {
      return createCanvasContext();
    },
    querySelector(selector) {
      for (const child of this.children) {
        if (matchesSelector(child, selector)) return child;
        const nested = child.querySelector(selector);
        if (nested) return nested;
      }
      return null;
    },
    querySelectorAll(selector) {
      const found = [];
      for (const child of this.children) {
        if (matchesSelector(child, selector)) found.push(child);
        found.push(...child.querySelectorAll(selector));
      }
      return found;
    }
  };
  return el;
}

function loadApp(options = {}) {
  const html = options.html || readIndexHtml();
  const script = extractInlineScript(html);
  const sampleText = extractEmbeddedSampleText(html);

  const localStorage = createLocalStorageStub();
  if (options.seedStorage) {
    for (const [k, v] of Object.entries(options.seedStorage)) {
      localStorage.setItem(k, typeof v === 'string' ? v : JSON.stringify(v));
    }
  }

  const elements = new Map();
  const sampleEl = createMiniElement('script');
  sampleEl.id = 'hamletSampleData';
  sampleEl.textContent = sampleText;
  elements.set('hamletSampleData', sampleEl);

  const document = {
    documentElement: createMiniElement('html'),
    getElementById(id) {
      if (!elements.has(id)) {
        const el = createMiniElement('div');
        el.id = id;
        elements.set(id, el);
      }
      return elements.get(id);
    },
    createElement(tag) {
      return createMiniElement(tag);
    },
    createElementNS(_ns, tag) {
      return createMiniElement(tag);
    },
    querySelectorAll() {
      return [];
    },
    querySelector() {
      return null;
    },
    addEventListener() {},
    removeEventListener() {}
  };

  const sandbox = {
    console: {
      log() {},
      warn() {},
      error(...args) {
        sandbox.consoleErrors.push(args.map(String).join(' '));
      }
    },
    consoleErrors: [],
    localStorage,
    document,
    window: {
      addEventListener() {},
      removeEventListener() {},
      open() {
        return { document: { write() {}, close() {} }, print() {}, onload: null };
      },
      print() {},
      prompt() { return null; },
      confirm() { return true; },
      alert() {}
    },
    crypto: crypto.webcrypto,
    Blob,
    URL: Object.assign(function URL() {}, {
      createObjectURL: () => 'blob:mock',
      revokeObjectURL() {}
    }),
    TextEncoder,
    TextDecoder,
    setTimeout: (fn, ms, ...args) => {
      const t = setTimeout(fn, ms, ...args);
      if (t && typeof t.unref === 'function') t.unref();
      return t;
    },
    clearTimeout,
    queueMicrotask,
    Date,
    Math,
    getComputedStyle: () => ({ getPropertyValue: () => '#000000' })
  };
  sandbox.window.localStorage = localStorage;
  sandbox.window.document = document;

  // Minimal FileReader supporting string-backed fake files for App.importData unit tests.
  sandbox.FileReader = class {
    readAsText(file) {
      queueMicrotask(() => {
        if (file && file._readError) {
          if (typeof this.onerror === 'function') this.onerror(new Error(file._readError));
          return;
        }
        if (typeof this.onload === 'function') {
          this.onload({ target: { result: String(file._content ?? '') } });
        }
      });
    }
  };

  vm.createContext(sandbox);
  vm.runInContext(script, sandbox, { filename: 'index.html<script>' });

  const api = vm.runInContext(`({
    App,
    SCHEMA_VERSION,
    normalizeText,
    toFiniteNumber,
    clampNumber,
    computeArcPoints,
    normalizeCharacter,
    ensureUniqueCharacterIds,
    slugifyFilename,
    buildProjectBackup,
    parseImportPayload,
    buildImportedCharacters,
    csvEscape,
    parseCsv,
    charactersToCsv,
    parseCharactersCsv,
    parseImportText,
    readJsonStorage
  })`, sandbox);

  // Convert cross-realm arrays/objects into plain host-realm values for deepStrictEqual.
  const plain = value => value === undefined ? undefined : JSON.parse(JSON.stringify(value));

  return {
    ...api,
    App: api.App,
    plain,
    localStorage,
    document,
    elements,
    sampleData: plain(JSON.parse(sampleText)),
    getElement: id => document.getElementById(id)
  };
}

module.exports = {
  REPO_ROOT,
  INDEX_HTML_PATH,
  DEMO_JSON_PATH,
  readIndexHtml,
  extractInlineScript,
  extractEmbeddedSampleText,
  loadApp
};
