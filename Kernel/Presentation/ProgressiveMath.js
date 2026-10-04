/* Report-only math rendering. Keep the full TeX in memory, typeset the visible
   expressions in small batches, and release SVGs after they leave the viewport. */
(() => {
  const expressions = new Map();
  const viewports = new Map();
  const waiting = new Set();
  let observer, initialized = false, available = false, running = false, printing = false;
  const printSources = new Map();
  let printDetails = [];

  function exposed(element) {
    for (let parent = element.parentElement; parent; parent = parent.parentElement) {
      if (parent.tagName === 'DETAILS' && !parent.open &&
          !parent.querySelector(':scope > summary')?.contains(element)) return false;
    }
    return true;
  }

  function release(element) {
    if (printing) return;
    const expression = expressions.get(element);
    if (expression.state !== 'rendered') return;
    const bounds = element.getBoundingClientRect();
    if (bounds.height) {
      expression.height = bounds.height;
      expression.width = Math.max(bounds.width, element.scrollWidth);
    }
    if (expression.viewport !== element && expression.viewport.clientWidth) {
      expression.scrollLeft = expression.viewport.scrollLeft;
    }
    // Keep the scroll range as well as the page height while the SVG is absent.
    element.style.minHeight = `${expression.height}px`;
    element.style[expression.display ? 'minWidth' : 'width'] = `${expression.width}px`;
    MathJax.typesetClear([element]);
    element.replaceChildren();
    expression.state = 'pending';
    element.dataset.state = 'pending';
    if (expression.viewport !== element) expression.viewport.scrollLeft = expression.scrollLeft;
  }

  function schedule() {
    if (!available || printing || running || !waiting.size) return;
    running = true;
    setTimeout(render, 0);
  }

  async function render() {
    if (printing) { running = false; return; }
    const batch = [];
    let characters = 0;
    for (const element of waiting) {
      const expression = expressions.get(element);
      if (!expression.visible || !exposed(element) || expression.state !== 'pending') {
        waiting.delete(element);
        continue;
      }
      if (batch.length && (batch.length >= 8 || characters + expression.tex.length > 1200)) break;
      waiting.delete(element);
      expression.state = 'rendering';
      element.dataset.state = 'rendering';
      element.setAttribute('aria-busy', 'true');
      // MathJax must measure the viewport width, not the off-screen placeholder.
      element.style.removeProperty('min-width');
      element.style.removeProperty('width');
      element.textContent = expression.tex;
      batch.push(element);
      characters += expression.tex.length;
    }
    try {
      if (batch.length) await MathJax.typesetPromise(batch);
      for (const element of batch) {
        const expression = expressions.get(element);
        expression.state = 'rendered';
        element.dataset.state = 'rendered';
        element.style.removeProperty('min-height');
        element.style.removeProperty('width');
        element.removeAttribute('aria-busy');
        const bounds = element.getBoundingClientRect();
        expression.height = bounds.height;
        expression.width = Math.max(bounds.width, element.scrollWidth);
        if (expression.viewport !== element) expression.viewport.scrollLeft = expression.scrollLeft;
        if (!expression.visible || !exposed(element)) release(element);
      }
    } catch (error) {
      // A renderer error must leave the exact expression accessible.
      MathJax.typesetClear(batch);
      for (const element of batch) {
        const expression = expressions.get(element);
        expression.state = 'source';
        element.dataset.state = 'source';
        element.style.removeProperty('min-height');
        element.style.removeProperty('min-width');
        element.style.removeProperty('width');
        element.textContent = expression.tex;
        element.removeAttribute('aria-busy');
      }
      console.error('Report formula rendering failed', error);
    } finally {
      running = false;
      schedule();
    }
  }

  function revealTarget() {
    if (!location.hash) return;
    let id;
    try { id = decodeURIComponent(location.hash.slice(1)); } catch { return; }
    const target = document.getElementById(id);
    if (!target) return;
    for (let parent = target.parentElement; parent; parent = parent.parentElement) {
      if (parent.tagName === 'DETAILS') parent.open = true;
    }
    requestAnimationFrame(() => target.scrollIntoView({block: 'start'}));
  }

  function start() {
    if (initialized) return;
    const main = document.querySelector('main');
    if (!main) return;
    initialized = true;
    const walker = document.createTreeWalker(main, NodeFilter.SHOW_TEXT);
    const textNodes = [];
    while (walker.nextNode()) {
      if (/\\[([]/.test(walker.currentNode.data)) textNodes.push(walker.currentNode);
    }
    for (const node of textNodes) {
      const pattern = /\\\([\s\S]*?\\\)|\\\[[\s\S]*?\\\]/g;
      const fragment = document.createDocumentFragment();
      let match, offset = 0;
      while ((match = pattern.exec(node.data))) {
        fragment.append(node.data.slice(offset, match.index));
        const element = document.createElement('span');
        const display = match[0].startsWith('\\[');
        element.className = `eft-math${display ? ' eft-display' : ''}`;
        element.dataset.state = 'pending';
        expressions.set(element, {tex: match[0], display, state: 'pending', visible: false});
        fragment.append(element);
        offset = pattern.lastIndex;
      }
      if (offset) {
        fragment.append(node.data.slice(offset));
        node.replaceWith(fragment);
      }
    }
    // A display span moves with its overflowing SVG during horizontal panning.
    // Observe its fixed scrollport instead, or panning would unload the formula.
    for (const [element, expression] of expressions) {
      const viewport = element.closest('.formula') || element;
      expression.viewport = viewport;
      expression.scrollLeft = 0;
      if (!viewports.has(viewport)) viewports.set(viewport, []);
      viewports.get(viewport).push(element);
    }
    observer = new IntersectionObserver(entries => {
      for (const entry of entries) {
        for (const element of viewports.get(entry.target)) {
          const expression = expressions.get(element);
          expression.visible = entry.isIntersecting && exposed(element);
          if (expression.visible && expression.state === 'pending') waiting.add(element);
          else if (!expression.visible) {
            waiting.delete(element);
            release(element);
          }
        }
      }
      schedule();
    }, {rootMargin: '160px 0px'});
    for (const [viewport, elements] of viewports) {
      if (elements[0] !== viewport) viewport.addEventListener('scroll', () => {
        if (!viewport.clientWidth) return;
        for (const element of elements) {
          const expression = expressions.get(element);
          if (expression.state === 'rendered') expression.scrollLeft = viewport.scrollLeft;
        }
      }, {passive: true});
      observer.observe(viewport);
    }
    document.addEventListener('toggle', event => {
      if (event.target.tagName !== 'DETAILS' || event.target.open) return;
      for (const element of event.target.querySelectorAll('.eft-math')) {
        if (!exposed(element)) {
          expressions.get(element).visible = false;
          waiting.delete(element);
          release(element);
        }
      }
    }, true);
    addEventListener('hashchange', revealTarget);
    addEventListener('beforeprint', () => {
      // Native printing cannot await asynchronous typesetting. Include the
      // complete source of off-screen formulas instead of printing placeholders.
      if (printing) return;
      printing = true;
      observer.disconnect();
      printDetails = [...main.querySelectorAll('details:not([open])')];
      for (const details of printDetails) details.open = true;
      for (const [element, expression] of expressions) {
        if (expression.state !== 'pending') continue;
        printSources.set(element, element.getAttribute('style'));
        element.removeAttribute('style');
        element.dataset.state = 'source';
        element.textContent = expression.tex;
      }
    });
    addEventListener('afterprint', () => {
      for (const [element, style] of printSources) {
        if (expressions.get(element).state === 'pending') {
          element.replaceChildren();
          element.dataset.state = 'pending';
        }
        if (style === null) element.removeAttribute('style');
        else element.setAttribute('style', style);
      }
      printSources.clear();
      for (const details of printDetails) details.open = false;
      printDetails = [];
      printing = false;
      for (const viewport of viewports.keys()) observer.observe(viewport);
      schedule();
    });
    revealTarget();
    schedule();
  }

  function failed() {
    start();
    observer?.disconnect();
    waiting.clear();
    for (const [element, expression] of expressions) {
      expression.state = 'source';
      element.dataset.state = 'source';
      element.style.removeProperty('min-height');
      element.style.removeProperty('min-width');
      element.style.removeProperty('width');
      element.textContent = expression.tex;
    }
  }

  window.EFTrixReport = {start, failed};
  window.MathJax = {
    tex: {inlineMath: [['\\(', '\\)']], displayMath: [['\\[', '\\]']]},
    svg: {fontCache: 'global'},
    startup: {
      typeset: false,
      pageReady() {
        return MathJax.startup.defaultPageReady().then(() => {
          available = true;
          start();
          schedule();
        });
      }
    }
  };
})();
