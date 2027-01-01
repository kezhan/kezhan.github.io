/* The mission of a city that teaches directions: walk from place to place with the compass of the round map, without any arrow on the ground.
 * The city's small file (villes/ID.js) holds it: mission: { qui, fait, depart: [lat, lon], dit, oui, etapes: [{ ou: [lat, lon], r, titre, la, faux, large }], fin: { q, c, ok, r } }
 *   etapes: one after the other. titre: what the bar says on the way ; la: what is said on arrival ; faux: what is said when one goes astray.
 *   large: if given, one must also stay within that many metres of the straight line from the step before (an axis) ; without it, only going away from the goal counts.
 *   fin: on the last step, one question whose answer was the key all along ; or fin: { niveaux: [{ q, c, ok, r } …] }, one question for each level of the game (0 the little ones), as in rue.js.
 * axe(o): o = { carte, fermer, dire, bouton, choix (the element of the choices), gagner(fait), titre(text, shown), son(name), niveau() }
 *   ouvrir(mission, metres) -> the person who gives it { nom, x, z, sorte: 'mission' } or null ; parler(d) ; temps(pos, dt, busy, otherQuest) every frame ; arreter() ; actif */
export function axe(o) {
  const { hypot, min, max } = Math; let M = null, P = [], D = null, e = null;      // the mission, its steps in metres, its start, and where one is: { i, mieux, tard }
  const au = (a, b, p) => { const u = [b[0] - a[0], b[1] - a[1]], n = u[0] * u[0] + u[1] * u[1] || 1, t = max(0, min(1, ((p[0] - a[0]) * u[0] + (p[1] - a[1]) * u[1]) / n)); return hypot(p[0] - a[0] - u[0] * t, p[1] - a[1] - u[1] * t); };
  function pas(i) { e = { i, mieux: 1e9, tard: 0 }; o.titre(M.etapes[i].titre, true); }
  function fin() {
    const q = M.fin.niveaux ? M.fin.niveaux[min(o.niveau ? o.niveau() : 0, M.fin.niveaux.length - 1)] : M.fin; e = null; o.titre('', false); o.son('fete'); o.carte({ nom: M.nom, portrait: M.qui, texte: q.q }); let essais = 0;
    const ordre = q.c.map((t, i) => [t, i]).sort(() => Math.random() - .5); ordre.forEach(([t, i]) => { const b = o.bouton(o.choix, t, () => { if (b.disabled) return; if (i !== q.ok && ++essais < 2) { b.disabled = true; b.classList.add('faux'); o.son('non'); return; }
      [...o.choix.children].forEach((k, r) => { k.disabled = true; if (ordre[r][1] === q.ok) k.classList.add('juste'); }); o.son(i === q.ok ? 'juste' : 'non'); o.carte({ nom: M.nom, portrait: M.qui, texte: q.r, suite: [['Continuer', o.fermer]] }); o.gagner(M.fait); }); });
  }
  return {
    get actif() { return !!e; }, get etape() { return e ? e.i : -1; }, get points() { return P; },
    ouvrir(m, metres) { M = m || null; e = null; P = []; D = null; if (!M) return null; P = M.etapes.map(q => metres(q.ou[0], q.ou[1])); const d = metres(M.depart[0], M.depart[1]); D = { nom: M.qui, x: d[0], z: d[1], sorte: 'mission' }; return D; },
    parler() { if (!M) return; o.carte({ nom: M.nom, portrait: M.qui, texte: M.dit, suite: [[M.oui, () => { o.fermer(); pas(0); }], ['Plus tard', o.fermer, true]] }); },
    temps(pos, dt, occupe, autre) {      // autre: another quest has begun, and has taken the bar
      if (e && autre) e = null; if (!e || occupe) return; const i = e.i, but = P[i], q = [pos.x, pos.z], d = hypot(but[0] - q[0], but[1] - q[1]), E = M.etapes[i]; e.tard -= dt;
      if (d < (E.r || 12)) { if (i === P.length - 1) { fin(); return; } o.son('juste'); o.dire(E.la, 7000); pas(i + 1); return; }
      e.mieux = min(e.mieux, d); const avant = i ? P[i - 1] : [D.x, D.z], perdu = E.large ? au(avant, but, q) > E.large : d > e.mieux + 60;
      if (perdu && e.tard <= 0) { e.tard = 14; e.mieux = d; o.dire(E.faux, 6000); }
    },
    arreter() { if (e) { e = null; o.titre('', false); } }
  };
}
