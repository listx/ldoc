// Node test for experiment 3, with a minimal fake DOM.
import { readFileSync } from 'node:fs';
import assert from 'node:assert/strict';
import { attachTabs } from './tabs.mjs';

function el(attrs) {
  const a = { ...attrs };
  const listeners = [];
  return {
    hidden: false, tabIndex: 0,
    dataset: { label: a['data-label'] },
    getAttribute: (k) => a[k],
    setAttribute: (k, v) => { a[k] = v; },
    addEventListener: (_, f) => listeners.push(f),
    click: () => listeners.forEach((f) => f()),
  };
}

// Three groups: python/rust, rust/go/python, macOS/Linux.
function page() {
  const byId = {};
  const spec = [['python', 'rust'], ['rust', 'go', 'python'], ['macOS', 'Linux']];
  const groups = spec.map((labels, g) => {
    const tabs = labels.map((l, t) => {
      const id = `p${g}-${t}`;
      byId[id] = el({});
      return el({ 'data-label': l, 'aria-controls': id });
    });
    return { querySelectorAll: () => tabs, tabs };
  });
  return {
    groups, byId,
    querySelectorAll: () => groups,
    getElementById: (id) => byId[id],
  };
}

const selected = (doc) => doc.groups.map((g) =>
  g.tabs.findIndex((t) => t.getAttribute('aria-selected') === 'true'));
const memory = () => { const m = new Map(); return { getItem: (k) => m.get(k) ?? null, setItem: (k, v) => m.set(k, v) }; };

const wasm = readFileSync(new URL('./tabs.wasm', import.meta.url));

// 1) Without a remembered label, every group selects its first tab.
let store = memory();
let doc = page();
await attachTabs(doc, wasm, store);
assert.deepEqual(selected(doc), [0, 0, 0]);
assert.equal(doc.byId['p0-1'].hidden, true);

// 2) Clicking "python" in group 1 selects python in groups 0 and 1,
//    and leaves group 2 (no python) alone.
doc.groups[1].tabs[2].click();
assert.deepEqual(selected(doc), [0, 2, 0]);
doc.groups[0].tabs[1].click();  // rust
assert.deepEqual(selected(doc), [1, 0, 0]);
doc.groups[2].tabs[1].click();  // Linux
assert.deepEqual(selected(doc), [1, 0, 1]);

// 3) The choice is remembered: a new page with the same storage starts
//    on Linux, and the groups without that label fall back to their first tab.
doc = page();
await attachTabs(doc, wasm, store);
assert.deepEqual(selected(doc), [0, 0, 1]);

// 4) A remembered label that the page doesn't have changes nothing.
store = memory();
store.setItem('ldoc-tab-label', 'haskell');
doc = page();
await attachTabs(doc, wasm, store);
assert.deepEqual(selected(doc), [0, 0, 0]);

// Timing: one click that syncs three groups, averaged.
const api = await attachTabs(page(), wasm, memory());
const n = 100000;
const t0 = performance.now();
for (let i = 0; i < n; i++) api.click(1, i % 3);
const t1 = performance.now();
console.log(`all tests pass; ${((t1 - t0) / n * 1000).toFixed(2)} us per click`);
