// Host side of experiment 3: owns the DOM and storage for tabs.wasm.
//
// Markup: each group is an element with class "tabs", holding buttons
// with role="tab" and a data-label, each followed by its panel
// (role="tabpanel"). Cinch decides which tab is selected; this file only
// reads the structure and applies the decisions.

const KEY = 'ldoc-tab-label';

export function attachTabs(doc, wasmBytes, storage) {
  const groups = [...doc.querySelectorAll('.tabs')].map((g) =>
    [...g.querySelectorAll('[role=tab]')].map((tab) => ({
      tab,
      panel: doc.getElementById(tab.getAttribute('aria-controls')),
    })));
  // Labels become small integers, so that only integers cross into wasm.
  const ids = new Map();
  const names = [];
  const idOf = (name) => {
    if (!ids.has(name)) { ids.set(name, names.length); names.push(name); }
    return ids.get(name);
  };
  const label = groups.map((tabs) => tabs.map(({ tab }) => idOf(tab.dataset.label)));

  const env = {
    dom_group_count: () => groups.length,
    dom_tab_count: (g) => groups[g].length,
    dom_tab_label: (g, t) => label[g][t],
    dom_set_selected: (g, t, on) => {
      const { tab, panel } = groups[g][t];
      tab.setAttribute('aria-selected', on ? 'true' : 'false');
      tab.tabIndex = on ? 0 : -1;
      panel.hidden = !on;
    },
    store_get_label: () => {
      let name = null;
      try { name = storage.getItem(KEY); } catch { /* storage may be off */ }
      return name !== null && ids.has(name) ? ids.get(name) : -1;
    },
    store_set_label: (id) => {
      try { storage.setItem(KEY, names[id]); } catch { /* storage may be off */ }
    },
  };
  // Synchronous instantiation: the module is tiny, and the page is then
  // ready before the load event.
  const instance = new WebAssembly.Instance(new WebAssembly.Module(wasmBytes), { env });
  const { tabs_init, tabs_click } = instance.exports;
  groups.forEach((tabs, g) => tabs.forEach(({ tab }, t) =>
    tab.addEventListener('click', () => tabs_click(g, t))));
  tabs_init();
  return { click: tabs_click };
}
