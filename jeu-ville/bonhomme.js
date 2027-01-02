/* The little man of the crossings, red and standing or green and walking: one drawing for the posts of the street and for the screen.
 *   image(vert, taille) a canvas, white on nothing, to be coloured ; svg(vert) the same for the page
 *   const H = heros({ ... }) : what the crossings mean for the one who plays on foot ; H.pas(x0, z0, dt, pousse, suit) after each step ; H.attend(x, z, X, Z) must somebody wait before stepping there */
import { bonhomme } from './regles.js?v=3';
const { hypot, sin, cos, ceil } = Math;
const TRAITS = { rouge: [[32, 26, 32, 40, 15], [28, 42, 28, 61, 7], [36, 42, 36, 61, 7], [21.5, 24, 21.5, 42, 5], [42.5, 24, 42.5, 42, 5]], vert: [[34, 25, 31, 39, 12], [31, 40, 39, 50, 7], [39, 50, 40, 61, 6.5], [30, 40, 26, 51, 7], [26, 51, 17, 59, 6.5], [36, 24, 46, 36, 5], [32, 24, 21, 31, 5], [21, 31, 19, 39, 5]] }, TETE = { rouge: [32, 11, 7], vert: [37, 11, 7] };
export function image(vert, T = 64) { const c = document.createElement('canvas'); c.width = c.height = T; const g = c.getContext('2d'), k = vert ? 'vert' : 'rouge'; g.scale(T / 64, T / 64); g.fillStyle = g.strokeStyle = '#fff'; g.lineCap = 'round'; g.beginPath(); g.arc(...TETE[k], 0, 7); g.fill(); TRAITS[k].forEach(([a, b, x, y, w]) => { g.lineWidth = w; g.beginPath(); g.moveTo(a, b); g.lineTo(x, y); g.stroke(); }); return c; }
export const svg = vert => { const k = vert ? 'vert' : 'rouge', [x, y, r] = TETE[k]; return '<svg viewBox="0 0 64 68" aria-hidden="true"><circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="currentColor"/><g stroke="currentColor" stroke-linecap="round">' + TRAITS[k].map(([a, b, c, d, w]) => '<path d="M' + a + ' ' + b + 'L' + c + ' ' + d + '" stroke-width="' + w + '"/>').join('') + '</g></svg>'; };

const MOTS = {
  rouge: 'Bonhomme rouge : on attend sur le trottoir.', force: 'Le bonhomme était rouge ! Les voitures avaient le vert : elles ne t’attendaient pas.', bravo: 'Tu as attendu le bonhomme vert. Bravo ! On regarde quand même des deux côtés.', milieu: 'Il est devenu rouge ? Pas de panique : finis de traverser, sans courir.',
  regarde: 'Ici, pas de bonhomme. Stop ! Regarde à gauche, à droite, encore à gauche. La voiture s’arrête ? Alors on traverse.', main: 'Donne la main à un grand. Stop ! On regarde à gauche, à droite, encore à gauche. La voiture s’arrête ? On traverse.'
};
export function heros(o) {      // o: { passages(), t(), pos(), cap(), age(), jour(), M, dire, faute(mot), gagne(), bouton, ouvrir() }
  let pousse = 0, attendu = null, quand = -99, force = null, sur = null, arrete = 0, dernier = '', T = 0, pret = null; const dit = (k, ms) => o.dire(MOTS[k], ms || 5000), une = k => { const v = o.M.passages || (o.M.passages = {}); if (v[k] === o.jour()) return false; v[k] = o.jour(); return true; };
  const attend = (x, z, X, Z, depuis = 99) => { const P = o.passages(); if (!P) return null; const p = P.sur(X, Z); if (!p || !p.feu) return null; const e = (X - p.a[0]) * p.d[0] + (Z - p.a[1]) * p.d[1], k = e < p.L / 2 ? 1 : -1, avant = k > 0 ? (x - p.a[0]) * p.d[0] + (z - p.a[1]) * p.d[1] : p.L - (x - p.a[0]) * p.d[0] - (z - p.a[1]) * p.d[1], dx = X - x, dz = Z - z;
    if (avant > .8 || (dx * p.d[0] + dz * p.d[1]) * k < .5 * hypot(dx, dz)) return null; const b = bonhomme(p, o.t()); return b.vert && b.depuis < depuis ? null : p; };      // only who steps off the pavement waits, not who walks along it
  const bord = (p, x, z) => { const e = (x - p.a[0]) * p.d[0] + (z - p.a[1]) * p.d[1]; return e < 1.7 || e > p.L - 1.7; };
  // the nearest crossing in front of the hero, from either side
  function devant(r) { const P = o.passages(), q = o.pos(), c = o.cap(); if (!P) return null; let m = null, d = r; for (const p of P.liste) { if (Math.abs(p.x - q.x) > 30 || Math.abs(p.z - q.z) > 30) continue; for (const [b, s] of [[p.a, 1], [p.b, -1]]) { const e = hypot(b[0] - q.x, b[1] - q.z); if (e < d && (sin(c) * p.d[0] + cos(c) * p.d[1]) * s > .35) { d = e; m = p; } } } return m && [m, d]; }
  function montrer(p, b) { const e = o.bouton, k = p ? (b.vert ? 'v' : 'r' + ceil(b.reste)) : ''; if (k === dernier) return; if (!p) e.hidden = true; else { e.hidden = false; if (dernier[0] !== k[0]) { e.className = b.vert ? 'vert' : 'rouge'; e.firstElementChild.innerHTML = svg(b.vert); e.setAttribute('aria-label', b.vert ? 'Bonhomme vert' : 'Bonhomme rouge'); } e.lastElementChild.textContent = b.vert ? '' : ceil(b.reste); } dernier = k; }
  return { attend, get attenteDe() { return attendu; }, cache() { montrer(null); pret = null; },
    // does the hero show that he wants to cross where there is no light ? the cars then stop (for ten seconds, no more)
    veut() { return pret && arrete < 10 ? pret : null; },
    // returns true when the step must be taken back: the little man is red
    pas(x0, z0, dt, avance, suit) { T += dt; const P = o.passages(); if (!P) return false; const q = o.pos(), p = attend(x0, z0, q.x, q.z), ici = P.sur(q.x, q.z); let non = false;
      if (p && force !== p) { if (attendu !== p || T - quand > 6) { dit('rouge', 4500); pousse = 0; } attendu = p; quand = T; if (!suit) pousse += dt; if (suit || pousse < 1.1) non = true; else { force = p; pousse = 0; o.faute(MOTS.force); } }
      else if (ici && ici !== sur && ici.feu && force !== ici && attendu === ici && T - quand < 25) { attendu = null; if (une('bravo')) { dit('bravo', 5500); o.gagne(); } }
      if (!non) { if (ici && ici.feu && ici === sur && ici !== force && !bord(ici, q.x, q.z) && !bonhomme(ici, o.t()).vert && une('milieu')) dit('milieu'); if (!ici && sur) { force = null; } sur = ici; }
      return non; },
    regarder(dt, pied) { const m = pied ? devant(6) : null, ici = pied && sur && sur.feu ? sur : null, f = ici || (m && m[0].feu ? m[0] : null); montrer(f, f && bonhomme(f, o.t())); pret = m && !m[0].feu && m[1] < 1.5 ? m[0] : null; arrete = pret ? arrete + dt : 0; if (m && !m[0].feu && m[1] < 2.2 && une('regarde')) dit(o.age() < 8 ? 'main' : 'regarde', 7500); }
  };
}
