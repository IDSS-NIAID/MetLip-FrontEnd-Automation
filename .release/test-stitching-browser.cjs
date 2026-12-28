const fs = require('node:fs');
const vm = require('node:vm');
const assert = require('node:assert/strict');
const path = require('node:path');
const source = fs.readFileSync(path.join(__dirname, '../inst/stitching/www/stitching.js'), 'utf8');
const events = {}, windowEvents = {}, messages = {}, frames = [];
let idle, focusCount = 0; const thinking = {hidden: true};
const root = {id: 'stitch-container', isConnected: true,
  querySelector: selector => selector === ".stitch-report-thinking" ? thinking : ({focus: () => {focusCount++;}}), scrollIntoView: () => {}};
const otherRoot = {id: 'other'};
const input = {matches: selector => selector === 'input[type=file]', parentElement: null,
  closest: selector => selector === '.metlip-stitching' ? root : null};
const outside = {matches: () => false, closest: () => null};
const window = {scrollX: 7, scrollY: 620,
  requestAnimationFrame: callback => frames.push(callback),
  scrollTo: position => {window.scrollX = position.left; window.scrollY = position.top;},
  addEventListener: (name, callback) => {windowEvents[name] = callback;}};
vm.runInNewContext(source, {window,
  document: {getElementById: id => id === root.id ? root : id === "stitch-report_busy" ? thinking : null,
    addEventListener: (name, callback) => {events[name] = callback;}},
  jQuery: () => ({on: (name, callback) => {idle = callback;}}),
  Shiny: {addCustomMessageHandler: (name, callback) => {messages[name] = callback;}}});
function flush() { while (frames.length) frames.shift()(); }
function browseAt(top) {window.scrollY = top; events.click({target: input});}
browseAt(620);
window.scrollY = 0;
events.change({target: input}); idle(); flush();
assert.equal(window.scrollY, 620);
assert.equal(window.scrollX, 7);
assert.equal(focusCount, 0);
events.wheel(); window.scrollY = 300; idle(); flush();
assert.equal(window.scrollY, 300);
browseAt(480); idle();
events.click({target: outside});
messages['metlip-stitching-scroll']({container: root.id}); flush(); idle(); flush();
assert.equal(window.scrollY, 0);
assert.equal(focusCount, 1);
browseAt(400); window.scrollY = 0; windowEvents.focus(); flush();
assert.equal(window.scrollY, 400);
events.pointerdown({target: outside}); window.scrollY = 200; idle(); flush();
assert.equal(window.scrollY, 200);
browseAt(500); events.keydown({key: 'PageDown'}); window.scrollY = 250; idle(); flush();
assert.equal(window.scrollY, 250);
browseAt(600); events.click({target: outside}); window.scrollY = 100; idle(); flush();
assert.equal(window.scrollY, 100);
messages['metlip-stitching-scroll']({container: 'missing'}); flush();
assert.equal(window.scrollY, 100);
events.wheel(); window.scrollY = 880;
events.pointerdown({target: input}); window.scrollY = 0;
events.click({target: input}); windowEvents.focus(); flush();
assert.equal(window.scrollY, 880);
window.scrollY = 0;
messages['metlip-stitching-scroll']({container: root.id});
windowEvents.focus(); flush();
assert.equal(window.scrollY, 880);
const download = {matches: () => false,
  closest: selector => selector === '.stitch-report-download' ? download : selector === '.metlip-stitching' ? root : null};
events.click({target: download});
assert.equal(thinking.hidden, false);
messages['metlip-stitching-report-ready']({id: 'stitch-report_busy'});
assert.equal(thinking.hidden, true);
console.log('15 browser behavior checks passed.');