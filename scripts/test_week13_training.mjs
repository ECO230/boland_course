import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import vm from 'node:vm';

const source = readFileSync(new URL('../week13/week_13.js', import.meta.url), 'utf8');

function training({ reduced = false, print = false } = {}) {
  const handlers = new Map();
  const timers = new Map();
  const classes = new Set();
  const visible = { adjust: false, repeat: false };
  const box = { style: {}, setAttribute(key, value) { this[key] = value; } };
  const pixels = { textContent: '' };
  const coordinates = { textContent: '' };
  const section = {
    dataset: {},
    classList: { toggle(name, active) { active ? classes.add(name) : classes.delete(name); } },
    querySelector(selector) {
      return {
        '#w13-predicted-box': box,
        '#w13-predicted-pixels': pixels,
        '#w13-predicted-coordinates': coordinates,
        '#w13-training-adjust.visible': visible.adjust,
        '#w13-training-repeat.visible': visible.repeat,
      }[selector] || null;
    },
  };
  let nextId = 0;
  const window = {
    location: { search: print ? '?print-pdf' : '' },
    matchMedia() { return { matches: reduced }; },
    setTimeout(callback, delay) { const id = ++nextId; timers.set(id, { callback, delay }); return id; },
    clearTimeout(id) { timers.delete(id); },
    addEventListener() {},
  };
  vm.runInNewContext(source, {
    document: { readyState: 'complete', querySelectorAll() { return [section]; } },
    window,
    URLSearchParams,
    Reveal: { isReady() { return true; }, on(name, callback) { handlers.set(name, callback); } },
  }, { filename: fileURLToPath(new URL('../week13/week_13.js', import.meta.url)) });
  const fragment = { closest() { return section; } };
  return {
    box, pixels, coordinates, section, visible, classes, timers,
    reveal() { handlers.get('fragmentshown')({ fragment }); },
    hide() { handlers.get('fragmenthidden')({ fragment }); },
    nextStep() {
      const [id, task] = [...timers].sort((a, b) => a[1].delay - b[1].delay)[0];
      timers.delete(id); task.callback();
    },
  };
}

for (const reduced of [false, true]) {
  const demo = training({ reduced });
  assert.equal(demo.section.dataset.trainingGuess, '0');
  demo.visible.adjust = true; demo.reveal();
  assert.equal(demo.section.dataset.trainingGuess, '1');
  demo.visible.repeat = true; demo.reveal();
  const steps = [demo.section.dataset.trainingGuess];
  assert.equal(demo.timers.size, 4, 'Repeat must not skip straight to the final answer');
  assert.equal(demo.classes.has('w13-training-moving'), !reduced);
  while (demo.timers.size) { demo.nextStep(); steps.push(demo.section.dataset.trainingGuess); }
  assert.deepEqual(steps, ['2', '3', '4', '5', '6']);
  assert.equal(demo.coordinates.textContent, '[50 30 58 62]');
  assert.match(demo.pixels.textContent, /98 103 102/);

  demo.reveal();
  demo.visible.repeat = false; demo.hide();
  assert.equal(demo.timers.size, 0, 'Going backward must cancel pending updates');
  assert.equal(demo.section.dataset.trainingGuess, '1');
}

const print = training({ reduced: true, print: true });
assert.equal(print.section.dataset.trainingGuess, '6');
assert.equal(print.timers.size, 0);
console.log('Passed: five updates in normal and reduced-motion modes; reverse navigation and print state.');
