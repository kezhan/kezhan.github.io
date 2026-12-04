/* The map under a scene: the place select of a game, not a row of chips.
 *
 * A card for the whole world, then a card per part in the order of its week. A card draws its place in the colour of
 * its week (`--tone`), says its week, names it, says what it is, and counts its days as small marks: lit (opened),
 * ready (may open), dark (not yet). A key over the cards says the three. The card of the place one looks at is lit
 * (`aria-current`). Whole over the world and over a part; a slim row close to a door; gone in a room (the CSS,
 * `monde_carte.css`, reads the scene's `data-mode`).
 *
 * Drawn first for the campus (`scene_campus.js`, its own copy until it moves here:
 * `book_advent/_tickets/open/carte_commune_des_mondes.md`); used by the ship (`scene_vaisseau.js`).
 *
 * `MondeCarte.make(host, page, o)`, o: {title, hint, places: [{name, kick, sub, tone, art, days (day numbers; none:
 * a bar per part), go}], parts: [{tone, days}]} (for the bars of the overview card). Returns {update(here)}, `here`
 * the index of the place one looks at in `places`, or -1 for none; call it when the view or a day changes.
 */
(function (global) {
  'use strict';

  var WORDS = {
    open: {en: 'opened', fr: 'ouvert'}, ready: {en: 'available', fr: 'disponible'}, locked: {en: 'not yet', fr: 'pas encore'},
    says: {en: '{name}, {kick}, {sub}: {n} of {m} days opened, {r} available',
           fr: '{name}, {kick}, {sub} : jours ouverts {n} sur {m}, disponibles {r}'}
  };

  function el(tag, cls, parent, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text != null) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }

  function make(host, page, o) {
    var parts = o.parts || [];
    var nav = el('nav', 'monde-site monde-carte', host);
    nav.setAttribute('aria-label', o.title);
    var head = el('div', 'monde-site-head', nav);
    el('span', 'monde-site-title', head, o.title);
    var key = el('span', 'monde-site-key', head);
    key.setAttribute('aria-hidden', 'true');
    ['open', 'ready', 'locked'].forEach(function (k) {
      var item = el('span', '', key);
      el('i', 'is-' + k, item);
      item.appendChild(document.createTextNode(page.tx(WORDS[k])));
    });
    if (o.hint) el('span', 'monde-site-hint', head, o.hint);
    var list = el('ol', 'monde-site-list', nav);
    var places = o.places.map(function (P) {
      var p = {P: P, marks: [], said: ''};
      var b = p.el = el('button', 'monde-site-card', el('li', '', list));
      b.type = 'button';
      b.style.setProperty('--tone', P.tone);
      var top = el('span', 'monde-site-top', b);
      el('span', 'monde-site-emblem', top).innerHTML = '<svg viewBox="0 0 48 36" aria-hidden="true" focusable="false">' + P.art + '</svg>';
      var stat = el('span', 'monde-site-stat', top);
      el('span', 'monde-site-kick', stat, P.kick);
      var meter = el('span', 'monde-site-meter', stat), row;
      meter.setAttribute('aria-hidden', 'true');
      if (P.days) {       /* a mark a day */
        row = el('span', 'monde-site-pips', meter);
        P.days.forEach(function () { p.marks.push(el('i', '', row)); });
      } else {       /* a bar a part */
        row = el('span', 'monde-site-bars', meter);
        parts.forEach(function (w) { var bar = el('i', '', row); bar.style.setProperty('--tone', w.tone); p.marks.push(bar); });
      }
      p.count = el('span', 'monde-site-count', meter);
      el('b', 'monde-site-name', b, P.name);
      el('span', 'monde-site-sub', b, P.sub);
      b.addEventListener('click', P.go);
      return p;
    });
    /* the arrows walk along the map, as in the menu of a game */
    list.addEventListener('keydown', function (e) {
      var at = -1, to;
      places.forEach(function (p, i) { if (p.el === document.activeElement) at = i; });
      if (at < 0) return;
      if (e.key === 'ArrowRight' || e.key === 'ArrowDown') to = Math.min(places.length - 1, at + 1);
      else if (e.key === 'ArrowLeft' || e.key === 'ArrowUp') to = Math.max(0, at - 1);
      else if (e.key === 'Home') to = 0;
      else if (e.key === 'End') to = places.length - 1;
      else return;
      e.preventDefault();
      places[to].el.focus();
    });

    var was;
    function update(here) {
      function opened(days) { return days.filter(function (d) { return page.state(d) === 'open'; }).length; }
      function ready(days) { return days.filter(function (d) { return page.state(d) === 'ready'; }).length; }
      var every = [];
      parts.forEach(function (w) { every = every.concat(w.days); });
      places.forEach(function (p, i) {
        var days = p.P.days || every, n = opened(days), m = days.length, r = ready(days);
        if (p.P.days) {
          p.P.days.forEach(function (d, k) {
            var st = page.state(d), c = 'is-' + (st === 'open' ? 'open' : st === 'ready' ? 'ready' : 'locked');
            if (p.marks[k].className !== c) p.marks[k].className = c;
          });
        } else {
          parts.forEach(function (w, k) { p.marks[k].style.setProperty('--k', (opened(w.days) / (w.days.length || 1)).toFixed(3)); });
        }
        if (p.count.textContent !== n + ' / ' + m) p.count.textContent = n + ' / ' + m;
        var said = page.tx(WORDS.says).replace('{name}', p.P.name).replace('{kick}', p.P.kick).replace('{sub}', p.P.sub)
          .replace('{n}', n).replace('{m}', m).replace('{r}', r);
        if (said !== p.said) { p.said = said; p.el.setAttribute('aria-label', said); }
        if (i === here) p.el.setAttribute('aria-current', 'location'); else p.el.removeAttribute('aria-current');
      });
      /* on a narrow screen the map is a strip one slides: the card of the place one goes to comes into view */
      if (here !== was && here >= 0 && list.scrollWidth > list.clientWidth + 2) {
        var li = places[here].el.parentNode;
        list.scrollLeft = li.offsetLeft - (list.clientWidth - li.offsetWidth) / 2;
      }
      was = here;
    }

    return {update: update, el: nav};
  }

  global.MondeCarte = {make: make};
})(window);
