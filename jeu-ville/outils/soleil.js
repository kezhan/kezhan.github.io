#!/usr/bin/env node
/* The sun of the city against plain geometry, without a screen (GR74): node jeu-ville/outils/soleil.js ; exit code 1 if something is wrong.
 * In every city (all are north of the tropic): at noon the sun stands due south, at a height of 90 − latitude + the sun's declination (+23.4 in June, −23.4 in December) ;
 * it rises on the east side and sets on the west side, north of east in June and south of east in December ; in between it never goes back.
 * The light that casts the shadows (lumiere) comes from the same side as the sun, at the sun's height or at BAS degrees when the sun is lower. */
'use strict';
const path = require('path');
(async () => {
  const { soleil, lumiere, LEVER, COUCHER, BAS } = await import('file://' + path.join(__dirname, '..', 'soleil.js'));
  const VILLES = { Oslo: 59.91, Paris: 48.86, 'Séville': 37.39, 'Pékin': 39.9, Tokyo: 35.68 }, JOURS = { juin: [172, 23.44], 'décembre': [355, -23.44] }, deg = r => r * 180 / Math.PI;
  let faux = 0; const ok = (v, t) => { if (!v) { faux++; console.log('  ✗ ' + t); } return v; };
  const lire = v => ({ h: deg(Math.asin(v[1])), az: (deg(Math.atan2(v[0], -v[2])) + 360) % 360, x: v[0], z: v[2] });      // height above the horizon ; azimuth from north through east (90 = east, 180 = south, 270 = west)
  for (const [nom, lat] of Object.entries(VILLES)) for (const [mois, [j, d]] of Object.entries(JOURS)) {
    const midi = lire(soleil(12, lat, j)), lever = lire(soleil(LEVER + .02, lat, j)), coucher = lire(soleil(COUCHER - .02, lat, j)), veut = 90 - lat + d, k = nom + ', ' + mois + ' : ';
    ok(Math.abs(midi.az - 180) < 1, k + 'at noon the sun is not due south (azimuth ' + midi.az.toFixed(0) + '°, 180 wanted)');
    ok(Math.abs(midi.h - veut) < .5, k + 'at noon the sun is ' + midi.h.toFixed(1) + '° high, ' + veut.toFixed(1) + '° wanted (90 − ' + lat + (d > 0 ? ' + ' : ' − ') + Math.abs(d) + ')');
    ok(lever.x > .3 && lever.h < 6, k + 'at sunrise the sun is not low on the east side (azimuth ' + lever.az.toFixed(0) + '°, height ' + lever.h.toFixed(1) + '°)');
    ok(coucher.x < -.3 && coucher.h < 6, k + 'at sunset the sun is not low on the west side (azimuth ' + coucher.az.toFixed(0) + '°, height ' + coucher.h.toFixed(1) + '°)');
    ok(d > 0 ? lever.z < 0 && coucher.z < 0 : lever.z > 0 && coucher.z > 0, k + 'sunrise and sunset are not ' + (d > 0 ? 'north' : 'south') + ' of east and west (azimuths ' + lever.az.toFixed(0) + '° and ' + coucher.az.toFixed(0) + '°)');
    for (const h of [LEVER + .02, 8, 10, 12, 15, 18, COUCHER - .02]) { const s = lire(soleil(h, lat, j)), l = lire(lumiere(h, lat, j)); ok(Math.abs(((l.az - s.az + 540) % 360) - 180) < .5 && Math.abs(l.h - Math.max(s.h, BAS)) < .5, k + 'at ' + h.toFixed(1) + ' h the light does not come from the sun’s side (sun ' + s.az.toFixed(0) + '° at ' + s.h.toFixed(1) + '°, light ' + l.az.toFixed(0) + '° at ' + l.h.toFixed(1) + '°)'); }
    let recule = 0, haut = 0, av = lever.az, hv = -1; for (let h = LEVER + .1; h < COUCHER; h += .1) { const s = lire(soleil(h, lat, j)); if (s.az < av - .01) recule++; if (h <= 12 ? s.h < hv - .01 : false) haut++; av = s.az; hv = s.h; }
    ok(!recule, k + 'the sun goes back towards the east ' + recule + ' time(s) during the day'); ok(!haut, k + 'the sun goes down before noon');
    console.log(k + 'sunrise ' + lever.az.toFixed(0) + '° ; noon ' + midi.az.toFixed(0) + '° at ' + midi.h.toFixed(1) + '° (wanted ' + veut.toFixed(1) + '°) ; sunset ' + coucher.az.toFixed(0) + '°');
  }
  console.log(faux ? faux + ' thing(s) wrong in the sky.' : 'The sky is true: noon due south at the right height, east to west, in the five cities, June and December ; the light comes from the sun’s side, never lower than ' + BAS + '°.'); process.exit(faux ? 1 : 0);
})();
