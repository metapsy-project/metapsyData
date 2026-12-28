// metapsyData website: color mode, function list on the reference pages, outline.
(function () {
  var root = document.documentElement;

  // Color mode: the visitor's choice, else the system setting. Runs before the page is drawn.
  function stored() { try { return localStorage.getItem('theme'); } catch (e) { return null; } }
  var system = matchMedia('(prefers-color-scheme: dark)');
  function setMode() {
    var mode = stored();
    root.dataset.bsTheme = mode === 'dark' || mode === 'light' ? mode : (system.matches ? 'dark' : 'light');
  }
  setMode();
  system.addEventListener('change', setMode);

  // Function list hidden by the visitor: also known before the page is drawn.
  try { if (localStorage.getItem('functions') === 'hidden') root.dataset.functions = 'hidden'; } catch (e) { /* private mode */ }

  // Groups of the function list glide open and closed.
  function slide(part, open) {
    var from = part.offsetHeight;
    if (part.slide) part.slide.cancel();
    part.hidden = false;
    var pane = part.closest('.mt-side-inner').getBoundingClientRect();
    var end = Math.min(part.offsetHeight, Math.ceil(pane.bottom - part.getBoundingClientRect().top));
    if (end <= 0 || matchMedia('(prefers-reduced-motion: reduce)').matches) { part.hidden = !open; return; }
    var space = getComputedStyle(part);
    function state(height) {
      return {
        height: height + 'px',
        opacity: height / end,
        paddingTop: height ? space.paddingTop : '0px',
        paddingBottom: height ? space.paddingBottom : '0px'
      };
    }
    var frames = [state(Math.min(from, end)), state(open ? end : 0)];
    part.style.overflow = 'hidden';
    part.slide = part.animate(frames, { duration: 260, easing: 'cubic-bezier(0.22, 1, 0.36, 1)', fill: 'forwards' });
    part.slide.onfinish = function () {
      part.hidden = !open;
      part.style.overflow = '';
      part.slide.cancel();
      part.slide = null;
    };
  }

  // The server also answers without ".html" and in lower case.
  function page(url) {
    return new URL(url, location.href).pathname.toLowerCase().replace(/\.html$/, '').replace(/\/(index)?$/, '');
  }

  // Called right after the list, so that nothing jumps while the page loads.
  window.mtFunctions = function () {
    var pane = document.querySelector('.mt-side-inner');
    var here = page(location.href);
    var current = Array.from(pane.querySelectorAll('a')).find(function (a) { return page(a.href) === here; });
    if (current) current.setAttribute('aria-current', 'page');
    pane.querySelectorAll('.mt-fold').forEach(function (fold) {
      var part = document.getElementById(fold.getAttribute('aria-controls'));
      var start = Boolean(current && part.contains(current));
      part.hidden = !start;
      fold.setAttribute('aria-expanded', String(start));
      fold.addEventListener('click', function () {
        var open = fold.getAttribute('aria-expanded') !== 'true';
        fold.setAttribute('aria-expanded', String(open));
        slide(part, open);
      });
    });
    // Show the current function in long groups.
    function reveal() {
      if (current && current.getBoundingClientRect().bottom > pane.getBoundingClientRect().bottom) {
        pane.scrollTop += current.getBoundingClientRect().top - pane.getBoundingClientRect().top - pane.clientHeight / 2;
      }
    }
    // The button beside the title hides the list; the page is then set up like the articles.
    var toggle = pane.querySelector('.mt-side-toggle');
    function setList(shown) {
      if (shown) delete root.dataset.functions; else root.dataset.functions = 'hidden';
      toggle.setAttribute('aria-expanded', String(shown));
      toggle.title = shown ? 'Hide function list' : 'Show function list';
      if (shown) reveal();
    }
    toggle.addEventListener('click', function () {
      var shown = root.dataset.functions === 'hidden';
      try { localStorage.setItem('functions', shown ? 'shown' : 'hidden'); } catch (e) { /* private mode */ }
      if (document.startViewTransition && !matchMedia('(prefers-reduced-motion: reduce)').matches) {
        // extra.css slides the list and moves the page while "sliding" is set
        var step = root.dataset.sliding = String(Date.now());
        document.startViewTransition(function () { setList(shown); }).finished.finally(function () {
          if (root.dataset.sliding === step) delete root.dataset.sliding;
        });
      } else {
        setList(shown);
      }
    });
    setList(root.dataset.functions !== 'hidden');
  };

  // "On this page" marks the section being read. Replaces Bootstrap's scrollspy, which
  // only watches the headings themselves and loses track inside longer sections.
  function followOutline() {
    var toc = document.getElementById('toc');
    if (!toc) return;
    var spy = window.bootstrap && bootstrap.ScrollSpy.getInstance(document.body);
    if (spy) spy.dispose();

    var entries = Array.from(toc.querySelectorAll('a.nav-link')).map(function (link) {
      return { link: link, heading: document.getElementById(decodeURIComponent(link.hash.slice(1))) };
    }).filter(function (entry) { return entry.heading; });
    if (!entries.length) return;

    var marked = null, picked = null, waiting = false;

    function reading() {
      // A heading counts once it is just below the navbar. Over the last screen this line
      // moves down to the bottom of the window, so that short sections at the end count too.
      var line = (parseFloat(getComputedStyle(root).scrollPaddingTop) || 0) + 32;
      var left = root.scrollHeight - innerHeight - scrollY;
      line += (innerHeight - line) * Math.max(0, 1 - left / innerHeight) * (scrollY > 0);
      var current = entries[0];
      entries.forEach(function (entry) {
        if (entry.heading.getBoundingClientRect().top <= line) current = entry;
      });
      return current;
    }

    function mark() {
      waiting = false;
      var entry = picked || reading();
      if (entry === marked) return;
      marked = entry;
      entries.forEach(function (other) {
        var item = other.link.parentElement;
        other.link.classList.toggle('active', item.contains(entry.link)); // also opens its group
        if (other === entry) other.link.setAttribute('aria-current', 'true');
        else other.link.removeAttribute('aria-current');
      });
      // Long outlines scroll along.
      var pane = toc.getBoundingClientRect(), at = entry.link.getBoundingClientRect();
      if (toc.scrollHeight > toc.clientHeight && (at.top < pane.top || at.bottom > pane.bottom)) {
        toc.scrollTop += at.top - pane.top - toc.clientHeight / 2;
      }
    }
    function update() {
      if (!waiting) { waiting = true; requestAnimationFrame(mark); }
    }

    // A clicked entry stays marked until the reader scrolls on.
    function pick(hash) {
      picked = entries.find(function (entry) { return entry.link.hash === hash; }) || null;
      update();
    }
    toc.addEventListener('click', function (event) {
      var link = event.target.closest('a.nav-link');
      if (link) pick(link.hash);
    });
    ['wheel', 'touchmove', 'keydown', 'pointerdown'].forEach(function (type) {
      addEventListener(type, function (event) {
        if (picked && !(event.target instanceof Node && toc.contains(event.target))) { picked = null; update(); }
      }, { passive: true });
    });
    addEventListener('hashchange', function () { pick(location.hash); });
    addEventListener('scroll', update, { passive: true });
    new ResizeObserver(update).observe(document.body); // images and formulas arriving late
    if (location.hash) pick(location.hash);
    mark();
  }
  // After pkgdown.js, which builds the outline the same way.
  if (window.jQuery) jQuery(followOutline);

  document.addEventListener('DOMContentLoaded', function () {
    var toggle = document.querySelector('.mt-theme');
    if (toggle) {
      toggle.hidden = false;
      toggle.addEventListener('click', function () {
        var mode = root.dataset.bsTheme === 'dark' ? 'light' : 'dark';
        try { localStorage.setItem('theme', mode); } catch (e) { /* private mode */ }
        root.dataset.bsTheme = mode;
      });
    }
  });
})();
