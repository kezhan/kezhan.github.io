/* The gestures of real life, said where they matter and no more: near the water, at the bus stop, beside a standing bus, at night, when one gets off to cross.
 *   const G = gestes({ M, S(), pos, temps(), libre(), nuit(), voyant(), pied(), jour(), garder, dire, muet(), autos(), arrets(), carte, mettre(), fermer, gagner }) ; G.pas(dt) ; G.descend(what one rides) ; G.faits
 * Each word comes at most three times in all, and never twice within three days: once understood, it is understood. Facts checked in outils-jeux/sources.md, « Safe in the street ». */
const { hypot, sin, cos, PI } = Math;
export const MOTS = {
  descend: 'On descend, on tient son engin à la main, et on traverse à pied. À pied, on s’arrête tout de suite.',
  eau: 'L’eau est tout près. En vrai, on reste loin du bord, et un grand garde les yeux sur toi, tout le temps.',
  arret: 'Pour attendre le bus, recule loin du bord. En descendant, attends qu’il reparte : devant un bus, personne ne te voit traverser.',
  angle: 'Un grand bus ! Tout près de lui, le conducteur ne te voit pas. Éloigne-toi, jusqu’à voir ses yeux.'
};
export const NUIT = {
  nom: 'Être vu la nuit', q: 'Il fait nuit, et tu portes un habit ordinaire. À ton avis, le conducteur d’une voiture te voit…', c: ['De très loin', 'Seulement de près'],
  r: 'Seulement de près : environ 30 mètres si tu es en sombre. À 50 km/h, une voiture les fait en deux secondes ! Un gilet réfléchissant renvoie la lumière des phares : on te voit de beaucoup plus loin.',
  mettre: 'Mettre le gilet', non: 'Plus tard', mis: 'Regarde tes bandes : elles renvoient la lumière ! En vrai, cherche-les aussi sur ton cartable.'
};
export const DESSIN = vu => '<svg class="dessinGens" viewBox="0 0 300 110" aria-hidden="true"><rect width="300" height="110" rx="12" fill="#1b2440"/><path d="M0 84h300v26H0z" fill="#39415c"/><path d="' + (vu ? 'M84 66L292 34v66z' : 'M84 66L176 51v32z') + '" fill="#ffe9a8" opacity=".28"/><path d="M12 78V62l12-3 9-16h34l12 16 8 3v16z" fill="#e2543b"/><path d="M29 59l6-11h27l8 11z" fill="#9fd3ee"/><circle cx="29" cy="80" r="9" fill="#11151f"/><circle cx="71" cy="80" r="9" fill="#11151f"/><g transform="translate(232 36)">' + (vu ? '<circle cx="10" cy="7" r="7" fill="#f1c49c"/><path d="M2 16h16v24H2z" fill="#e8f03c"/><path d="M2 23h16M2 32h16" stroke="#fff" stroke-width="3.500"/><path d="M4 40h5v18H4zM11 40h5v18h-5z" fill="#33456e"/>' : '<circle cx="10" cy="7" r="7" fill="#4a4556"/><path d="M2 16h16v24H2zM4 40h5v18H4zM11 40h5v18h-5z" fill="#2a3350"/>') + '</g></svg>';
export function gestes(o) {
  let t = 0, dernier = -99, calme = 0; const V = () => o.M.gestes || (o.M.gestes = {});
  const peut = k => { const v = V()[k]; return !v || v[1] < 3 && o.jour() - v[0] > 2; }, note = k => { const v = V()[k]; V()[k] = [o.jour(), (v ? v[1] : 0) + 1]; dernier = o.temps(); o.garder(); };
  function dit(k, force) { if (!peut(k) || !force && (o.temps() - dernier < 40 || !o.muet())) return false; note(k); o.dire(MOTS[k], 7000); return true; }
  // open water within a step or two (not a fountain), and not from the top of a bridge
  const eau = () => { const S = o.S(), q = o.pos; if (S.sur(q.x, q.z, q.y)) return false; for (let i = 0; i < 8; i++) if ([2.4, 6, 10].every(r => S.case_(q.x + sin(i * PI / 4) * r, q.z + cos(i * PI / 4) * r) === 4)) return true; return false; };
  const pres = (l, r) => l.some(a => hypot(a[0] - o.pos.x, a[1] - o.pos.z) < r);
  function nuit() {
    note('nuit'); o.carte({ nom: NUIT.nom, texte: NUIT.q, dessin: DESSIN(false) }); NUIT.c.forEach(c => o.choix(c, () => { o.repondre(NUIT.r, DESSIN(true)); o.suite(NUIT.mettre, () => { o.mettre(); o.fermer(); o.dire(NUIT.mis, 6500); }); o.suite(NUIT.non, o.fermer, true); o.gagner(); }));
  }
  return {
    descend() { dit('descend', !V().descend); },
    pas(dt) {
      if (!o.libre()) { calme = 0; return; } calme = o.immobile() ? calme + dt : 0; if ((t += dt) < .5) return; t = 0; if (!o.pied()) return;
      if (calme > 1.5 && o.nuit() > .6 && !o.voyant() && peut('nuit') && o.temps() - dernier > 40 && o.muet()) return nuit();      // a card only for somebody who has stopped
      const q = o.pos; if (peut('angle') && o.autos().some(a => a.bus && a.o.visible && a.v < .4 && Math.abs(a.y - q.y) < 3 && hypot(a.x - q.x, a.z - q.z) < 7.5) && dit('angle')) return;
      if (peut('arret') && pres(o.arrets(), 3.6) && dit('arret')) return; if (peut('eau') && eau()) dit('eau');
    }
  };
}
