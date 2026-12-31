/* The creature that follows you. It is not real, and says so. It comes from Academia (same models, same three forms), it grows with what the child understands, and each form gives a power that helps to look at the true city.
 * compagnon(THREE, o) → { objet, adopter(f), appris(n), temps(dt, pos, cache), fiche(), forme, proche(pos) } ; o: { M, h(x, z, y), passe, carte, fermer, garder, dire, Son, $, tr, noms, caches(): what there is still to find } */
import { ailes } from './ciel.js?v=1';
const { abs, hypot, atan2, sin, cos, min, max, round, PI } = Math;
export const SEUILS = [0, 8, 25];      // things understood together, to reach the forms 1, 2 and 3
export const POUVOIRS = ['Le flair : elle te dit où se cache une découverte.', 'Le grand saut : tu sautes bien plus haut.', 'La plume : tu redescends tout doucement.'];
export function compagnon(THREE, o) {
  const objet = new THREE.Group(), { $ } = o; let c = null, nom = '', charge = null, x = 0, z = 0, y = 0, cap = 0, numero = 0, attente = 0, lent = 0, G = null, D = null, enVol = 0;
  const ami = () => o.M.ami, forme = () => { const n = ami() ? ami().n || 0 : -1; return n < 0 ? 0 : 1 + SEUILS.filter((s, i) => i && n >= s).length; };
  async function habiller() { const a = ami(), n = a ? a.f + forme() : ''; if (n === nom) return; nom = n; const k = ++numero; if (!n) { if (c) c.objet.removeFromParent(); c = null; return; } charge = charge || import('../academia/js/jeu3d/creatures3d.js'); try { const q = await (await charge).creerCreature(n); if (k !== numero || !q) return; if (c) c.objet.removeFromParent(); c = q; G = D = null; q.objet.traverse(x => { if (x.name === 'aileG') G = x; if (x.name === 'aileD') D = x; }); c.objet.scale.setScalar(.62 + forme() * .09); objet.add(c.objet); x = z = 0; } catch (e) { console.warn('compagnon', e.message); } }
  function fiche() {
    const a = ami(), K = a && o.noms[a.f]; if (!a) return; const f = forme(), n = a.n || 0, suite = SEUILS[f];
    o.carte({ nom: K.nom, texte: suite ? 'Je grandis quand tu comprends quelque chose. Encore {n}, et je me transforme !'.replace('{n}', suite - n) : 'J’ai fini de grandir. Toi, pas encore : continue !', suite: [['On continue', o.fermer], ['Reste jouer ici', () => { delete o.M.ami; o.garder(); habiller(); o.fermer(); o.dire('Elle te fait un signe de la patte. Tu la retrouveras en cherchant bien.'); }, true]] });
    const l = document.createElement('ul'); l.className = 'pouvoirs'; POUVOIRS.forEach((t, i) => { const p = document.createElement('li'); p.textContent = t; if (i >= f) p.className = 'plus-tard'; l.appendChild(p); }); $('texte').after(l);
    const p = document.createElement('p'); p.className = 'note'; p.textContent = 'La ville est vraie. Cette créature est imaginaire : elle vient d’Academia.'; $('carte').appendChild(p); if (c) c.jouer('joie'); flairer();
  }
  function flairer() { const p = o.pos, l = o.caches().map(q => [hypot(q.x - p.x, q.z - p.z), q]).filter(q => q[0] > 6).sort((a, b) => a[0] - b[0])[0]; if (!l) return; const e = document.createElement('p'); e.className = 'comptoir'; const d = ['le nord', 'le nord-est', 'l’est', 'le sud-est', 'le sud', 'le sud-ouest', 'l’ouest', 'le nord-ouest'][(round(atan2(l[1].x - p.x, -(l[1].z - p.z)) / (PI / 4)) + 8) % 8]; e.textContent = 'Je sens quelque chose vers {x}, à {n} mètres !'.replace('{x}', o.tr(d)).replace('{n}', max(10, round(l[0] / 10) * 10)); $('carte').insertBefore(e, $('choix')); }
  return { objet, fiche, get forme() { return forme(); }, get c() { return c; }, get place() { return [x, y, z]; },
    adopter(f) { const a = (o.M.amis = o.M.amis || {}); if (ami()) a[ami().f] = ami().n || 0; o.M.ami = { f, n: a[f] || 0 }; o.garder(); habiller(); },
    appris() { const a = ami(); if (!a) return; const av = forme(); a.n = (a.n || 0) + 1; o.garder(); if (forme() > av) { habiller(); setTimeout(() => { o.Son.bruit('fete'); o.dire('Transformation ! Ta créature a un nouveau pouvoir.', 6500); }, 900); } else if (c) c.jouer('joie'); },
    proche(pos) { return c && c.objet.visible && hypot(x - pos.x, z - pos.z) < 2.4 && attente > 1.2 ? { t: 'Ma créature', f: fiche } : null; },
    temps(dt, pos, cache, v, vol, t) {
      habiller(); if (!c) return; objet.visible = !cache; if (cache) { x = z = 0; return; } attente = v > .3 ? 0 : attente + dt; const dx = pos.x - x, dz = pos.z - z, d = hypot(dx, dz);
      if (d > 14 || !x && !z) { for (const a of [2.4, 3.9, .8, 5.4]) { const X = pos.x + sin(a) * 1.5, Z = pos.z + cos(a) * 1.5; if (o.passe(pos.x, pos.z, pos.y, X, Z)) { x = X; z = Z; break; } x = pos.x; z = pos.z; } y = o.h(x, z, pos.y); return; }
      const vv = d > 1.9 ? min(8.2, (d - 1.5) * 3.2) : 0, e = atan2(dx, dz), k = atan2(sin(e - cap), cos(e - cap)); cap += k * min(1, dt * 7); let m = vv * dt; if (m) { const X = x + dx / d * m, Z = z + dz / d * m; if (o.passe(x, z, y, X, Z)) { x = X; z = Z; lent = 0; } else if (o.passe(x, z, y, X, z)) x = X; else if (o.passe(x, z, y, x, Z)) z = Z; else { m = 0; if ((lent += dt) > 1.5) x = z = lent = 0; } }
      if (G && vol !== null && vol !== undefined) { enVol = 1; const X = pos.x + sin(cap + 1.2) * 1.4, Z = pos.z + cos(cap + 1.2) * 1.4, k = min(1, dt * 4); x += (X - x) * k; z += (Z - z) * k; y += (vol + .3 + .15 * sin(t * 3) - y) * k; c.objet.position.set(x, y, z); c.objet.rotation.y = cap; c.temps(dt, 0); ailes({ g: G, d: D }, t, 12, .9); return; }
      const s = o.h(x, z, enVol ? pos.y : y); y += (s - y) * min(1, dt * (enVol ? 4 : 14)); if (abs(s - y) < .1) enVol = 0; if (enVol && G) { c.objet.position.set(x, y, z); c.objet.rotation.y = cap; c.temps(dt, 0); ailes({ g: G, d: D }, t, 14, 1); return; } c.objet.position.set(x, y, z); c.objet.rotation.y = cap; c.temps(dt, m);
    } };
}
