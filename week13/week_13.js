/* Illustrative guesses make the comparison with labeled training data visible. */
const initializeWeek13Training = () => {
  const guesses = [
    { box: [8, 98, 50, 48], pixels: [[38, 24, 31], [42, 36, 29], [27, 45, 40], [22, 31, 18], [29, 35, 26], [24, 32, 21]] },
    { box: [100, 8, 44, 48], pixels: [[44, 30, 23], [51, 42, 38], [35, 49, 27], [30, 39, 29], [31, 36, 22], [28, 41, 27]] },
    { box: [78, 70, 58, 62], pixels: [[59, 72, 65], [61, 75, 70], [63, 77, 69], [28, 43, 57], [27, 45, 56], [25, 44, 52]] },
    { box: [30, 8, 58, 62], pixels: [[78, 85, 84], [81, 89, 88], [80, 90, 91], [33, 52, 68], [32, 54, 67], [30, 53, 63]] },
    { box: [45, 35, 58, 62], pixels: [[94, 99, 98], [96, 101, 100], [97, 103, 102], [35, 59, 74], [34, 58, 73], [33, 58, 70]] },
    { box: [51, 29, 58, 62], pixels: [[97, 102, 101], [99, 104, 103], [100, 106, 105], [36, 60, 76], [35, 59, 75], [34, 59, 71]] },
    { box: [50, 30, 58, 62], pixels: [[98, 103, 102], [100, 105, 104], [101, 107, 106], [36, 61, 77], [35, 60, 76], [34, 60, 72]] }
  ];
  const runs = new Map();
  const trainingSections = () => document.querySelectorAll('section.w13-source:has(#w13-predicted-box)');
  const printView = () => new URLSearchParams(window.location.search).has('print-pdf');
  const reducedMotion = () => window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  const stop = section => {
    (runs.get(section) || []).forEach(window.clearTimeout);
    runs.delete(section);
  };
  const pixelArray = rows => {
    const formatted = rows.map(row => row.map(v => String(v).padStart(3)).join(' '));
    return [`[[[${formatted[0]}]`, `  [${formatted[1]}]`, `  [${formatted[2]}]`,
      '  ...,', `  [${formatted[3]}]`, `  [${formatted[4]}]`, `  [${formatted[5]}]]]`].join('\n');
  };
  const showGuess = (section, index, animate = false) => {
    const box = section.querySelector('#w13-predicted-box');
    if (!box) return;
    const guess = guesses[index];
    section.classList.toggle('w13-training-moving', animate && !reducedMotion());
    ['x', 'y', 'width', 'height'].forEach((key, i) => {
      box.setAttribute(key, guess.box[i]);
      box.style[key] = `${guess.box[i]}px`;
    });
    section.querySelector('#w13-predicted-pixels').textContent = pixelArray(guess.pixels);
    section.querySelector('#w13-predicted-coordinates').textContent = `[${guess.box.join(' ')}]`;
    section.dataset.trainingGuess = String(index);
  };
  const update = section => {
    if (!section?.querySelector('#w13-predicted-box')) return;
    stop(section);
    if (printView()) {
      showGuess(section, guesses.length - 1);
    } else if (section.querySelector('#w13-training-repeat.visible')) {
      // Keep the instructional steps in reduced-motion mode; showGuess disables
      // smooth movement while the box and example values still update in order.
      showGuess(section, 2, true);
      runs.set(section, [3, 4, 5, 6].map((index, i) =>
        window.setTimeout(() => showGuess(section, index, true), (i + 1) * 1300)
      ));
    } else if (section.querySelector('#w13-training-adjust.visible')) {
      showGuess(section, 1, true);
    } else {
      showGuess(section, 0);
    }
  };
  const attach = () => {
    trainingSections().forEach(update);
    Reveal.on('fragmentshown', ({ fragment }) => update(fragment.closest('section')));
    Reveal.on('fragmenthidden', ({ fragment }) => update(fragment.closest('section')));
    Reveal.on('slidechanged', ({ currentSlide }) => {
      trainingSections().forEach(stop);
      update(currentSlide);
    });
    window.addEventListener('beforeprint', () => trainingSections().forEach(section => {
      stop(section);
      showGuess(section, guesses.length - 1);
    }));
    window.addEventListener('afterprint', () => trainingSections().forEach(update));
  };
  if (typeof Reveal !== 'undefined') {
    if (Reveal.isReady()) attach();
    else Reveal.on('ready', attach);
  }
};
if (document.readyState === 'loading') {
  document.addEventListener('DOMContentLoaded', initializeWeek13Training, { once: true });
} else {
  initializeWeek13Training();
}
