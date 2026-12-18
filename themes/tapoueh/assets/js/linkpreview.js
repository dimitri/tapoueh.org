// Link previews: a small card when hovering or focusing a link of the
// article that has an entry in the page's #lp-data JSON (written by
// layouts/partials/linkpreviews.html, keyed by href). All data is in the
// page; nothing is fetched. Content goes in with textContent only.
(function () {
  'use strict';
  var src = document.getElementById('lp-data');
  if (!src) return;
  var db;
  try { db = JSON.parse(src.textContent); } catch (e) { return; }
  // Site-relative URLs in the data assume the site is served from "/".
  // When it is served under a prefix (a staged preview), the build rewrites
  // href and src attributes but not this JSON: recover the prefix from this
  // script's own URL, which lives at <prefix>/js/.
  var me = document.currentScript || document.querySelector('script[src*="/js/linkpreview"]');
  var prefix = me ? new URL(me.src, location.href).pathname.replace(/\/js\/[^/]*$/, '') : '';
  function lookup(href) {
    if (db[href]) return db[href];
    if (prefix && href.indexOf(prefix + '/') === 0) return db[href.slice(prefix.length)];
    return null;
  }
  var links = [];
  document.querySelectorAll('main a[href]').forEach(function (a) {
    var e = lookup(a.getAttribute('href'));
    if (!e || !e.title) return;
    if (e.img && e.img.charAt(0) === '/') e = Object.assign({}, e, { img: prefix + e.img });
    a.dataset.lpKind = e.kind || '';
    a.dataset.lpSite = e.site || '';
    a.dataset.lpTitle = e.title;
    ['desc', 'meta', 'badge', 'asof', 'img'].forEach(function (k) {
      if (e[k]) a.dataset['lp' + k.charAt(0).toUpperCase() + k.slice(1)] = e[k];
    });
    links.push(a);
  });
  if (!links.length) return;

  var OPEN_DELAY = 300, CLOSE_DELAY = 200, GAP = 8;
  var card = null, current = null, openTimer = 0, closeTimer = 0;

  function el(tag, cls, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text) e.textContent = text;
    return e;
  }

  function build() {
    card = el('div', 'lp-card');
    card.id = 'lp-card';
    card.setAttribute('role', 'tooltip');
    card.hidden = true;
    card.addEventListener('mouseenter', function () { clearTimeout(closeTimer); });
    card.addEventListener('mouseleave', scheduleClose);
    document.body.appendChild(card);
  }

  function fill(a) {
    var d = a.dataset;
    card.replaceChildren();
    card.dataset.kind = d.lpKind || '';
    if (d.lpImg) {
      var img = el('img', 'lp-img');
      img.src = d.lpImg;
      img.alt = '';
      img.loading = 'eager';
      card.appendChild(img);
    }
    var body = el('div', 'lp-body');
    var top = el('div', 'lp-site', d.lpSite);
    if (d.lpBadge) {
      var b = el('span', 'lp-badge lp-' + d.lpBadge.replace(/[^a-z-]/g, ''), d.lpBadge);
      top.appendChild(b);
    }
    body.appendChild(top);
    body.appendChild(el('div', 'lp-title', d.lpTitle));
    if (d.lpDesc) body.appendChild(el('div', 'lp-desc', d.lpDesc));
    var meta = d.lpMeta || '';
    if (d.lpKind === 'github' && d.lpAsof) meta += (meta ? ' · ' : '') + 'status as of ' + d.lpAsof;
    if (meta) body.appendChild(el('div', 'lp-meta', meta));
    card.appendChild(body);
  }

  function place(a) {
    var r = a.getClientRects()[0] || a.getBoundingClientRect();
    var vw = document.documentElement.clientWidth, vh = window.innerHeight;
    var w = card.offsetWidth, h = card.offsetHeight;
    var left = Math.min(Math.max(GAP, r.left), vw - w - GAP);
    var below = r.bottom + GAP, above = r.top - GAP - h;
    var top = (below + h <= vh - GAP || above < GAP) ? below : above;
    card.style.left = (left + window.scrollX) + 'px';
    card.style.top = (top + window.scrollY) + 'px';
  }

  function show(a) {
    if (!card) build();
    if (current && current !== a) current.removeAttribute('aria-describedby');
    current = a;
    fill(a);
    card.hidden = false;
    place(a);
    a.setAttribute('aria-describedby', 'lp-card');
  }

  function hide() {
    clearTimeout(openTimer);
    if (!card || card.hidden) return;
    card.hidden = true;
    if (current) current.removeAttribute('aria-describedby');
    current = null;
  }

  function scheduleOpen(a) {
    clearTimeout(closeTimer);
    clearTimeout(openTimer);
    if (current === a && card && !card.hidden) return;
    openTimer = setTimeout(function () { show(a); }, OPEN_DELAY);
  }

  function scheduleClose() {
    clearTimeout(openTimer);
    clearTimeout(closeTimer);
    closeTimer = setTimeout(hide, CLOSE_DELAY);
  }

  var hover = window.matchMedia('(hover: hover) and (pointer: fine)').matches;
  links.forEach(function (a) {
    if (hover) {
      a.addEventListener('mouseenter', function () { scheduleOpen(a); });
      a.addEventListener('mouseleave', scheduleClose);
    }
    a.addEventListener('focus', function () { if (a.matches(':focus-visible')) scheduleOpen(a); });
    a.addEventListener('blur', scheduleClose);
  });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape') hide(); });
  window.addEventListener('resize', hide);
})();
