/* The ship's map under the scene (`monde_carte.js`): a card for the whole ship, a card per section in the order of its
 * week, each section drawn in a few strokes in the colour of its week. The same map as the campus; the author, 02-12:
 * « tu peux améliroer la légende ? voir campu ».
 *
 * `VaisseauCarte.make(host, page, weeks, site, go)`: weeks as in `scene_vaisseau.js` ({def, css, days0}), site its SITE
 * words (`site.places`, four names, replaces the sections' own: the children's calendars of ia_prez give theirs),
 * go {over(), zone(i)}. Returns the map ({update(here)}, here -1 for none, 0 the whole ship, 1 to 4 a section).
 */
(function (global) {
  'use strict';

  /* 48 by 36: `b` a body, `d` a line on it, `w` what is lit (a hatch, a window), `g` the stream behind the engines */
  var ART = [
    /* Words: the stern section, its six hatches, the fir on its deck, a capsule coming in */
    '<rect class="b" x="7" y="12" width="36" height="18" rx="2"/><path class="d" d="M13 12v18M37 12v18"/>' +
    '<path class="b" d="M25 2.5l4.5 9.5h-9z"/>' +
    '<circle class="w" cx="18" cy="17.5" r="2"/><circle class="w" cx="25" cy="17.5" r="2"/><circle class="w" cx="32" cy="17.5" r="2"/>' +
    '<circle class="w" cx="18" cy="24.5" r="2"/><circle class="w" cx="25" cy="24.5" r="2"/><circle class="w" cx="32" cy="24.5" r="2"/>' +
    '<rect class="b" x="0.5" y="30" width="6" height="4" rx="2"/><path class="d" d="M7.5 31l4-2.5" stroke-dasharray="1.6 1.6"/>',
    /* Proof: the test lab, two domes and the robot arm on its roof */
    '<rect class="b" x="5" y="15" width="38" height="15" rx="2"/>' +
    '<path class="b" d="M10 15a5.5 5.5 0 0 1 11 0zM24 15a4.5 4.5 0 0 1 9 0z"/><path class="d" d="M37 15l1.5-7 4.5-2.5"/>' +
    '<circle class="w" cx="13" cy="20" r="1.8"/><circle class="w" cx="24" cy="20" r="1.8"/><circle class="w" cx="35" cy="20" r="1.8"/>' +
    '<circle class="w" cx="13" cy="25.5" r="1.8"/><circle class="w" cx="24" cy="25.5" r="1.8"/><circle class="w" cx="35" cy="25.5" r="1.8"/>',
    /* Memory: the cargo truss, its containers stacked two high, the gantry over them */
    '<path class="d" d="M3 32V6h42v26M3 9.5h42"/>' +
    [8, 19, 30].map(function (x) {
      return '<rect class="b" x="' + x + '" y="12.5" width="10" height="8" rx=".8"/><rect class="b" x="' + x + '" y="21.5" width="10" height="8" rx=".8"/>' +
             '<path class="w" d="M' + (x + 3.5) + ' 15h3v3h-3zM' + (x + 3.5) + ' 24h3v3h-3z"/>';
    }).join('') + '<path class="g" d="M1 31h46"/>',
    /* Orchestration: the bow, the bridge with its windows, the mast and the star, an escort ahead */
    '<path class="b" d="M2 19h28l15 5.5-15 5.5H2z"/><path class="b" d="M10 19v-6.5h15V19z"/><path class="d" d="M17.5 12.5V5M15 7.5h5"/>' +
    '<path class="w" d="M17.5 0.5l1 2.5 2.5 1-2.5 1-1 2.5-1-2.5-2.5-1 2.5-1zM12.5 14.5h10v2.5h-10z"/>' +
    '<circle class="w" cx="7" cy="23" r="1.6"/><circle class="w" cx="14" cy="23" r="1.6"/><circle class="w" cx="21" cy="23" r="1.6"/>' +
    '<circle class="w" cx="7" cy="27" r="1.6"/><circle class="w" cx="14" cy="27" r="1.6"/><circle class="w" cx="21" cy="27" r="1.6"/>' +
    '<path class="d" d="M36 9l7 2.2-7 2.2z"/>'
  ];
  /* the whole ship from its side: the engines and their stream, a section per week in its colour, the bow */
  function whole(weeks) {
    var t = weeks.map(function (w) { return w.css; });
    return '<path class="g" d="M1 18.5h-4M1 21.5h-5M1 24.5h-4"/><rect class="b" x="1" y="16" width="5" height="10" rx="1"/>' +
           '<path class="d" d="M8 15l3-9h4l2 9"/>' +
           '<rect class="b" style="--tone:' + t[0] + '" x="7" y="14.5" width="10" height="13" rx="1"/>' +
           '<rect class="b" style="--tone:' + t[1] + '" x="18" y="15.5" width="8.5" height="11" rx="1"/>' +
           '<path class="d" style="--tone:' + t[2] + '" d="M27 21h6"/><rect class="b" style="--tone:' + t[2] + '" x="28" y="17" width="4.5" height="8" rx=".6"/>' +
           '<path class="b" style="--tone:' + t[3] + '" d="M33.5 15.5h6l7.5 5.5-7.5 5.5h-6z"/>' +
           '<path class="w" d="M38.5 9.5l.7 1.8 1.8.7-1.8.7-.7 1.8-.7-1.8-1.8-.7 1.8-.7z"/>';
  }

  var WORDS = {
    title: {en: 'The ship', fr: 'Le vaisseau'},
    kick: {en: 'overview', fr: "vue d'ensemble"},
    sub: {en: 'Stern to bow, the 24 hatches', fr:'De la poupe à la proue, les 24 écoutilles'},
    week: {en: 'Week ', fr: 'Semaine '},
    places: [{en: 'Requests in', fr: 'Arrivée des demandes'}, {en: 'Test lab', fr: "Labo d'essais"},
             {en: 'Cargo & log', fr: 'Soute et journal'}, {en: 'Bridge', fr: 'Passerelle'}]
  };

  function make(host, page, weeks, site, go) {
    var places = [{name: page.tx(site.over), kick: page.tx(WORDS.kick), sub: page.tx(WORDS.sub), tone: '#eef2ff',
                   art: whole(weeks), go: go.over}];
    weeks.forEach(function (wk, i) {
      places.push({name: page.tx(wk.def.name), kick: page.tx(WORDS.week) + (i + 1), sub: page.tx((site.places || WORDS.places)[i]),
                   tone: wk.css, art: ART[i], days: wk.days0.map(function (d) { return d.day; }),
                   go: function () { go.zone(i); }});
    });
    var carte = global.MondeCarte.make(host, page, {
      title: page.tx(WORDS.title), hint: page.say('hint'), places: places,
      parts: weeks.map(function (wk) { return {tone: wk.css, days: wk.days0.map(function (d) { return d.day; })}; })
    });
    carte.el.style.setProperty('--cards', places.length);
    weeks.forEach(function (wk, i) { carte.el.style.setProperty('--c' + (i + 1), wk.css); });
    return carte;
  }

  global.VaisseauCarte = {make: make};
})(window);
