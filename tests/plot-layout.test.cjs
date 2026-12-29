const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');
const path = require('node:path');
let queued = [], handlers = {}, sent = [];
function plot(id, key, width, height, container) {
  return {id, key, width, height, container, visible: true, loading: false,
    getBoundingClientRect() { return {width: this.visible ? this.width : 0, height: this.visible ? this.height : 0}; },
    getClientRects() { return this.visible ? [1] : []; },
    getAttribute() { return this.key; }, querySelector() { return {}; },
    classList: {contains(name) { return name === 'recalculating' && this.owner.loading; }},
    closest() { return {direction: this.container >= 1080 ? 'row' : 'column',
      getBoundingClientRect: () => ({width: this.container}),
      querySelector: () => ({getBoundingClientRect: () => ({width: 300})})}; }
  };
}
const first = plot('a-scores', 'pca_scores', 1100, 850, 1408);
const second = plot('b-scores', 'pca_scores', 640, 850, 640);
[first, second].forEach(p => { p.classList.owner = p; });
const roots = [first, second].map((p, i) => ({
  getAttribute: () => ['a-', 'b-'][i], querySelectorAll: () => [p]
}));
const document = {querySelectorAll: () => roots};
function $(arg) {
  if (typeof arg === 'function') { arg(); return; }
  return {on(events, fn) { events.split(' ').forEach(e => { handlers[e.split('.')[0]] = fn; }); }};
}
const Shiny = {setInputValue(name, value) { sent.push({name, value: JSON.parse(JSON.stringify(value))}); }};
// R installs the contents of inst/ directly under the package root.
const root = path.join(__dirname, '..');
const resources = fs.existsSync(path.join(root, 'inst')) ? path.join(root, 'inst') : root;
vm.runInNewContext(fs.readFileSync(path.join(resources, 'processing/www/plot_layout.js'), 'utf8'), {
  document, $, Shiny, getComputedStyle: row => ({flexDirection: row.direction}),
  window: {Shiny, requestAnimationFrame: fn => queued.push(fn), addEventListener: (name, fn) => { handlers[name] = fn; }},
  ResizeObserver: class { constructor(fn) { handlers.observer = fn; } observe() {} }
});
function flush() { const callbacks = queued; queued = []; callbacks.forEach(fn => fn()); }
flush();
assert.equal(sent.length, 2);
assert.equal(sent[0].name, 'a-plot_geometry');
assert.equal(sent[0].value.pca_scores.width, 1100);
assert.equal(sent[1].value.pca_scores.width, 640);
handlers.resize(); flush(); assert.equal(sent.length, 2, 'Unchanged geometry must not create reactive loops');
first.visible = false; handlers.resize(); flush(); assert.equal(sent.length, 2, 'Hidden zero dimensions must not replace the last visible size');
first.visible = true; first.width = 700; first.container = 700;
handlers['shiny:value'](); flush();
assert.equal(sent.at(-1).value.pca_scores.width, 700);
assert.equal(sent.at(-1).value.pca_scores.legend_position, 'bottom');
assert.equal(sent.at(-1).name, 'a-plot_geometry');
first.loading = true; first.width = 400; handlers.observer(); flush();
assert.equal(sent.at(-1).value.pca_scores.width, 700, 'Do not capture an unfinished render');
first.loading = false; first.key = 'pca_loadings'; handlers['shiny:value'](); flush();
assert.equal(sent.at(-1).value.pca_scores.width, 700);
assert.equal(sent.at(-1).value.pca_loadings.width, 400);
console.log('Plot geometry event checks passed.');
