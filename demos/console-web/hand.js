// What hand.lisp asks of a page, as a person who looks at it. It is no part of the page:
// the debugging port of the browser runs it. An expression whose value has the functions.
(function () {
  const bare = (s) => s.replace(/\s+/g, '');
  const squeeze = (s) => s.replace(/\s+/g, ' ').trim();
  const shown = (e) => e.checkVisibility({checkVisibilityCSS: true});
  const caption = (e) => {
    const named = e.labels && e.labels.length ? e.labels[0] : e.closest('label');
    return named ? named.textContent : e.getAttribute('aria-label') || '';
  };
  const label = (e) => e.textContent || e.getAttribute('aria-label') || '';
  const inRow = (node) => {
    const around = node.parentElement && getComputedStyle(node.parentElement);
    return around && around.display.endsWith('flex') && around.flexDirection.startsWith('row');
  };
  const text = (node) => {
    if (node.nodeType === Node.TEXT_NODE) return node.data;
    if (node.nodeType !== Node.ELEMENT_NODE || !shown(node) || node.matches('script, style, option')) return '';
    if (node.matches('[role=tab]')) return ' ' + squeeze(label(node)) + ' ';
    if (node.matches('button')) return ' [ ' + squeeze(label(node)) + ' ] ';
    if (node.matches('input[type=checkbox]')) return node.checked ? ' [x] ' : ' [ ] ';
    if (node.matches('input, textarea')) return ' ' + (node.value || node.placeholder) + ' ';
    if (node.matches('select')) return ' ‹ ' + squeeze(Array.from(node.selectedOptions, (o) => o.textContent).join(', ')) + ' › ';
    const inside = Array.from(node.childNodes, text).join('');
    if (node.matches('td, th')) return inside + '  ';
    return getComputedStyle(node).display.startsWith('inline') || inRow(node) ? inside : '\n' + inside + '\n';
  };
  return {
    // a line for each block, with buttons, boxes and choices as a terminal draws them
    text: () => text(document.body).split('\n').map(squeeze).filter((line) => line).join('\n'),
    // count what the page is telling its server, from now on
    watch: () => {
      const fetch = window.fetch;
      window.telling = 0;
      window.fetch = (...request) => {
        window.telling++;
        return fetch(...request).finally(() => { window.telling--; });
      };
      return true;
    },
    told: () => window.telling === 0,
    commit: () => Number((document.getElementById('ui-0') || {dataset: {}}).dataset.uiCommit || 0),
    typing: () => !!document.activeElement && document.activeElement.matches('input, textarea'),
    // mark what the person points at; false when it is not there. WANTED has no spaces
    find: (wanted, right) => {
      document.querySelectorAll('[data-hand]').forEach((e) => e.removeAttribute('data-hand'));
      const all = (selector) => Array.from(document.querySelectorAll(selector)).filter(shown);
      const button = /^\[(.+)\]$/.exec(wanted);
      let found = all('input[type=checkbox]')
        .filter((e) => (e.checked ? '[x]' : '[]') + bare(caption(e)) === wanted);
      if (!found.length && button) found = all('button').filter((e) => bare(label(e)) === button[1]);
      for (const selector of button ? [] : ['[role=tab]', 'tbody tr', 'a, summary, [role=option]']) {
        if (!found.length) found = all(selector).filter((e) => bare(label(e)).startsWith(wanted));
      }
      if (right) {
        const there = found.filter((e) => e.getBoundingClientRect().left > innerWidth / 2);
        if (there.length) found = there;
      }
      if (!found.length) return false;
      found[0].setAttribute('data-hand', '');
      window.hit = false;
      found[0].addEventListener('click', () => { window.hit = true; }, {once: true, capture: true});
      return true;
    },
    // did the last click arrive there? The page may have moved under the mouse, and then it
    // is false; a click that led to another page has left nothing behind
    hit: () => window.hit !== false,
    // what scrolls on the right side, and the page, to their end or their beginning
    scroll: (down) => {
      const long = Array.from(document.querySelectorAll('*')).filter((e) =>
        shown(e) && e.scrollHeight > e.clientHeight + 4 && /auto|scroll/.test(getComputedStyle(e).overflowY) &&
        e.getBoundingClientRect().right > innerWidth * 0.7);
      for (const e of long.concat(document.scrollingElement)) e.scrollTop = down ? e.scrollHeight : 0;
      return true;
    },
    // bring the innermost element with WANTED into sight
    show: (wanted) => {
      let last = null;
      for (const e of document.body.querySelectorAll('*')) if (shown(e) && bare(label(e)).includes(wanted)) last = e;
      if (last) last.scrollIntoView({block: 'nearest'});
      return !!last;
    },
  };
})()
