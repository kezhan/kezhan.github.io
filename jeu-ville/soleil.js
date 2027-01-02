/* Where the sun stands, without a screen: nothing but geometry (no import), so that a robot can check it with Node alone (outils/soleil.js).
 *   soleil(h, lat, j) → [x, y, z], a unit vector from the ground to the sun: x east, y up, z south (the axes of the city). h the hour of the game, lat the latitude in degrees, j the day of the year (1 to 365).
 *   lumiere(h, lat, j) → the same direction on the ground, never lower than BAS degrees: what lights the city and casts its shadows. With the true height of a winter sun (18° at noon in Paris, 7° in Oslo) every street lies
 *     in the shade of its houses all day and the city turns grey: so the shadows always point the true way, but below BAS degrees they are shorter than the real ones. The sun one sees in the sky is the true one.
 * True: at noon the sun is due south, 90 − latitude + declination high ; it rises and sets where it does that day (north of east in June, south of east in December) ; the shadows follow.
 * Not true, and said: the day of the game lasts from LEVER to COUCHER in every city and every season (the sky's colours are set by the clock), so the sun's real course of that day is stretched over these hours:
 * a winter day is not shorter here, the sun only stays lower and sweeps less of the sky. By night the light is the moon's, as before. */
const { sin, cos, acos, asin, tan, PI, max, min, hypot } = Math, RAD = PI / 180;
export const LEVER = 5.7, COUCHER = 20.6, BAS = 28;      // the day of the game, the same everywhere (heure.js turns the sky's colours at these hours) ; the lowest the light comes from (degrees)
export const declinaison = j => -23.44 * cos(2 * PI * (j + 10) / 365);      // the sun's declination in degrees: +23.4 around 21 June, −23.4 around 21 December
export const jourDeLAn = d => Math.floor((Date.UTC(d.getFullYear(), d.getMonth(), d.getDate()) - Date.UTC(d.getFullYear(), 0, 0)) / 864e5);
export function soleil(h, lat = 48.86, j = 172) {
  h = (h % 24 + 24) % 24;
  if (h <= LEVER || h >= COUCHER) { const x = ((h + 24 - COUCHER) % 24) / (24 - COUCHER + LEVER), v = [cos(-1.3 + x * 2.9) * .75, max(.24, sin(PI * x) * .95), sin(-1.3 + x * 2.9) * .6 + .3], n = hypot(...v); return v.map(c => c / n); }      // the night: the moon's light, as it always was
  const p = lat * RAD, d = declinaison(j) * RAD, w0 = acos(max(-1, min(1, -tan(p) * tan(d)))), w = h < 12 ? -w0 * (12 - h) / (12 - LEVER) : w0 * (h - 12) / (COUCHER - 12);      // the hour angle: 0 at noon, ∓ the true half-day at the game's sunrise and sunset
  const v = [-cos(d) * sin(w), max(0, sin(p) * sin(d) + cos(p) * cos(d) * cos(w)), cos(d) * sin(p) * cos(w) - sin(d) * cos(p)], n = hypot(...v); return v.map(c => c / n);
}
export function lumiere(h, lat, j) { const v = soleil(h, lat, j), e = asin(v[1]); if (e >= BAS * RAD) return v; const n = hypot(v[0], v[2]) || 1, c = cos(BAS * RAD); return [v[0] / n * c, sin(BAS * RAD), v[2] / n * c]; }
