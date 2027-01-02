/* The cities of Curiopolis. To add one: its small file villes/ID.js (copy defense.js), and its two lines here. A city is shown as soon as it is here: add it only when its files are in villes/ and checked.
 * The game, the map where one chooses, the tools (node) all read this list. How to build the files of a city: outils-jeux/tickets/GR43.md.
 * One entry: nom, pays, iso (country, two letters: road rules, emergency numbers), langues (spoken there, the first one first), gauche (true where one drives on the left), centre [latitude, longitude] of the 3D map (the same as in outils/villes.json),
 *   regard [latitude, longitude] of what one sees first on arrival, arrivee [latitude, longitude] where one stands then, when it is not the « depart » of the map (the famous thing must be whole, on a phone too, with no tree in front),
 *   dit (a few words under the name), hop (said when one arrives), drapeau [viewBox, svg], dessin (its famous monument, svg 64 × 64), portail (where its portal leads when there are only two cities),
 *   and, for a city that came after Paris and Luxembourg: monuments, loin (monuments.js), panneaux (histoire.js), rues (histoires-rues.js), credit. */
import luxembourg from './luxembourg.js';
import paris from './paris.js';
import pekin from './pekin.js';
import defense from './defense.js';
import rome from './rome.js';
import jardin from './jardin.js';
import eiffel from './eiffel.js';
import londres from './londres.js';
import berlin from './berlin.js';
import wenzhou from './wenzhou.js';
import seville from './seville.js';
import oslo from './oslo.js';
import shanghai from './shanghai.js';
import tokyo from './tokyo.js';
export const VILLES = { luxembourg, paris, eiffel, jardin, defense, rome, londres, pekin, berlin, shanghai, wenzhou, seville, oslo, tokyo };
Object.keys(VILLES).forEach(id => { VILLES[id].id = id; });
export const ids = () => Object.keys(VILLES);
// where the portal of a city leads: the city it names, or the next one of the list
export const autre = id => { const l = ids(), v = VILLES[id]; return v && VILLES[v.portail] ? v.portail : l[(l.indexOf(id) + 1) % l.length]; };
// metres on the 3D map of a city (x east, z south), from a latitude and a longitude
export const metres = (id, la, lo) => { const c = VILLES[id].centre; return [(lo - c[1]) * 111320 * Math.cos(c[0] * Math.PI / 180), (c[0] - la) * 111195]; };
// great-circle distance between two cities, in kilometres
export const km = (a, b) => { const r = Math.PI / 180, [p, q] = [VILLES[a].centre, VILLES[b].centre], h = Math.sin((q[0] - p[0]) * r / 2) ** 2 + Math.cos(p[0] * r) * Math.cos(q[0] * r) * Math.sin((q[1] - p[1]) * r / 2) ** 2; return 12742 * Math.asin(Math.sqrt(h)); };
