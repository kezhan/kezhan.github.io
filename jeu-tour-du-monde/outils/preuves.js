// Les preuves du grand tour et des premiers pas (grands.js), appelées par verifier.js : chaque réponse est recalculée quand elle peut l'être.
'use strict';
const D = Math.PI / 180;
module.exports = function (dit, G, MONDE, DESSINS) {
  const PAYS = MONDE.map(([nom, cont, rings]) => ({ nom, cont, rings }));
  const dansAnneau = (a, x, y) => { let c = false, n = a.length / 2, lon = [], s = a[0] / 10; for (let i = 0; i < n; i++) { let l = a[2 * i] / 10; while (l - s > 180) l -= 360; while (l - s < -180) l += 360; lon.push(s = l); } for (const X of [x, x + 360, x - 360]) { let d = false; for (let i = 0, j = n - 1; i < n; j = i++) { const yi = a[2 * i + 1] / 10, yj = a[2 * j + 1] / 10; if ((yi > y) !== (yj > y) && X < (lon[j] - lon[i]) * (y - yi) / (yj - yi) + lon[i]) d = !d; } c = c || d; } return c; };
  const en = (lat, lon) => PAYS.find(p => p.nom !== 'Antarctique' && p.rings.some(a => dansAnneau(a, lon, lat))) || null;
  const vec = (la, lo) => [Math.cos(la * D) * Math.cos(lo * D), Math.cos(la * D) * Math.sin(lo * D), Math.sin(la * D)];
  const ang = (a, b) => Math.acos(Math.max(-1, Math.min(1, vec(...a).reduce((s, x, i) => s + x * vec(...b)[i], 0)))), km = (a, b) => ang(a, b) * 6371;
  const cap = (a, b) => { const m = l => Math.log(Math.tan(Math.PI / 4 + l * D / 2)); let d = b[1] - a[1]; if (d > 180) d -= 360; if (d < -180) d += 360; return (Math.atan2(d * D, m(b[0]) - m(a[0])) / D + 360) % 360; };
  const V = G.VOYAGE9, tout = V.flatMap(s => s.questions.map(q => ({ ...q, s }))), Q = (e, i) => { const q = tout.find(x => x.s.id === 'g-' + e && x.id === i); if (!q) throw new Error('question absente : ' + e + ' ' + i); return q; };
  const num = t => { const m = /−?\d[\d\u00a0]*(?:,\d+)?/.exec(t); return m ? +m[0].replace('−', '-').replace(/\u00a0/g, '').replace(',', '.') : NaN; };

  // la forme
  dit(V.length >= 8, 'au moins huit étapes nouvelles'); dit(V.every((s, i) => !i || s.niveau > V[i - 1].niveau) && V[0].niveau >= 8.5 && V[V.length - 1].niveau <= 12, 'étapes de plus en plus dures');
  [G.VOYAGE3.map(s => s.niveau).concat(G.NIVEAUX[4]), G.NIVEAUX[7].concat(V.map(s => s.niveau))].forEach(l => dit(l.every((x, i) => !i || x >= l[i - 1]), 'niveaux croissants : ' + l));
  for (const s of V) {
    const p = en(s.lat, s.lon); dit(p && p.nom === s.pays, `${s.id} : le ballon se pose en ${p && p.nom}`); dit(!!DESSINS.objets[s.objet], `${s.id} : pas de dessin ${s.objet}`);
    dit(new Set(s.questions.map(q => q.id)).size === s.questions.length && s.questions.length >= 5, `${s.id} : questions`); dit(/Qui suis-je\u00a0\?$/.test(s.enigme) && !s.enigme.replace(/Équateur|équateur/, '').includes(s.pays), `${s.id} : l'énigme dit la réponse`);
    if (s.tire) for (const l in s.tire) dit(s.questions.filter(q => q.lot === l).length > s.tire[l], `${s.id} : lot ${l}`);
  }
  for (const q of tout) {
    const n = q.s.id + ' ' + q.id; dit(q.aide && q.aide.length > 20 && /[.!)]$/.test(q.aide), n + " : pas d'explication");
    if (q.c) { dit(q.c.length === 4 && new Set(q.c).size === 4, n + ' : quatre réponses différentes'); dit(q.c.every(c => c.length < 50), n + ' : réponse trop longue'); }
    if (q.pays) { dit(PAYS.some(p => p.nom === q.pays), n + ' : pays inconnu ' + q.pays); dit(!q.t.includes(q.pays), n + ' : la question dit la réponse'); }
    if (q.fig) dit(!!G.FIGURES[q.fig], n + ' : figure'); dit(!/’|  | [?!:;]|\d \d{3}|undefined|\.\.\./.test(q.t + q.aide), n + ' : typographie'); dit((q.t + q.aide).length < 330, n + ' : trop long');
    // la même question nulle part ailleurs
    dit(tout.filter(x => x.t === q.t).length === 1, n + ' : question en double');
    if (q.cap) { const c = cap(...q.cap), noms = ['nord-est', 'sud-est', 'sud-ouest', 'nord-ouest'], e = Math.abs((c % 90) - 45); dit(noms[Math.floor(c / 90)] === q.c[0] && e < 25, `${n} : cap ${c.toFixed(0)}`); }
    if (q.km) { const k = km(q.km[0], q.km[1]); dit(Math.abs(k - q.km[2]) < 100 && Math.abs(k / 800 - num(q.c[0])) < 0.6, `${n} : ${k.toFixed(0)} km`); }
    if (q.points) { const l = q.points.map(p => km(q.depuis, p)); dit(l.every((x, i) => !i || x > l[i - 1] * 1.3), `${n} : ${l.map(Math.round)}`); }
    if (q.point) for (const [a, b] of [[0, 0], [0.6, 0], [-0.6, 0], [0, 1.2], [0, -1.2]]) { const p = en(q.point[0] + a, q.point[1] + b); dit(q.pays ? p && p.nom === q.pays : !p, `${n} : en ${q.point} on est en ${p && p.nom}`); }
    if (q.route) {      // on avance d'un dixième de degré à la fois, tout droit
      let [la, lo, sens, cont] = q.route, p = null, dep = en(la, lo), k = 0; const cote = [];
      for (const d of [-0.8, 0, 0.8]) { let a = la + (sens === 'est' ? d : 0), o = lo + (sens === 'sud' ? d : 0); for (k = 0, p = null; k < 3000; k++) { if (sens === 'sud') a -= 0.1; else { o += 0.1; if (o > 180) o -= 360; } p = en(a, o); if (p && p !== dep && (!cont || p.cont === cont)) break; } cote.push(p && p.nom); }
      dit(cote.every(c => c === q.pays), `${n} : on arrive en ${cote}`);
    }
    if (q.antipode) { const a = [-q.antipode[0], q.antipode[1] - 180]; dit(km(a, [-44, 171]) < 1100 && [[-30, -71], [-34, 18], [35, 103]].every(x => km(a, x) > 4000) && !en(...a), n + ' : antipode'); }
    if (q.arc) { const [a, b, min] = q.arc, A = vec(...a), B = vec(...b), w = ang(a, b); let h = 0; for (let t = 0; t <= 1; t += 0.01) { const z = (Math.sin((1 - t) * w) * A[2] + Math.sin(t * w) * B[2]) / Math.sin(w); h = Math.max(h, Math.asin(z) / D); } dit(h > min, `${n} : le chemin monte à ${h.toFixed(1)}°`); }
    if (q.moitie) dit(q.moitie.every((x, i) => i ? Math.abs(x - 45) > 12 : Math.abs(x - 45) < 1), n + ' : mi-chemin');
  }
  // les calculs, refaits depuis les figures
  const T = (f, l, k) => num(G.FIGURES[f].lignes.find(x => x[0] === l)[k]), pop = p => T('peuples', p, 1), sup = p => T('peuples', p, 2), som = Object.fromEntries(G.FIGURES.sommets.lignes);
  const egal = (e, i, v, tol = 0.001) => { const q = Q(e, i); dit(Math.abs(num(q.c[0]) - v) <= tol * Math.max(1, Math.abs(v)), `${e} ${i} : ${v} et non ${q.c[0]}`); };
  egal('nigeria', 'deux', (pop('Inde') + pop('Chine')) / 1000, 0.02); egal('nigeria', 'fois', pop('États-Unis') / pop('France'), 0.03); egal('nigeria', 'huit', (pop('Inde') + pop('Chine')) / 1000, 0.06);
  dit(['Inde', 'Brésil', 'France'].every(p => Math.abs(sup(p) / 9.6 - 1) > 0.1 || Math.abs(pop('Chine') / pop(p) - 4) > 1) && Math.abs(pop('Chine') / pop('États-Unis') - 4) < 0.2 && Math.abs(sup('États-Unis') / sup('Chine') - 1) < 0.02, 'nigeria grand');
  const croit = (e, i, f, sens) => { const l = Q(e, i).c.map(f); dit(l.every((x, k) => !k || (x - l[k - 1]) * sens > 0), `${e} ${i} : ${l}`); };
  croit('nigeria', 'range', pop, 1); croit('coree', 'range', p => T('densites', p, 1), -1); croit('groenland', 'vastes', p => ({ Russie: 17.1, Canada: 10, Brésil: 8.5, Inde: 3.3 })[p], -1); croit('islande', 'oceans', p => ({ Pacifique: 165, Atlantique: 85, Indien: 70, Arctique: 15 })[p], -1);
  dit(pop('Brésil') < pop('Inde') && sup('Brésil') > 2 * sup('Inde') && sup('Brésil') < sup('Chine'), 'nigeria piege');
  egal('madagascar', 'pole', 40000 / 4); egal('madagascar', 'echelle', 40000 / 40); egal('madagascar', 'bateau', 40 * 24); egal('madagascar', 'demi', 40000 / 2);
  dit(Math.abs(som.Everest - som['mont Blanc'] - 4000) < 60, 'nepal ecart'); dit(Math.abs(11000 - som.Everest - 2000) < 200, 'nepal fosse'); egal('nepal', 'froid', 20 - 6 * 3);
  egal('coree', 'calcul', 20e6 / 1e5); egal('coree', 'fois', T('densites', 'France', 1) / T('densites', 'Canada', 1)); egal('coree', 'terre', 8000 / 150, 0.07); dit(10e6 / 5e4 === 200 && 30e6 / 3e5 === 100, 'coree compare');
  const cl = Object.fromEntries(G.FIGURES.climats.lignes.map(l => [l[0], l.slice(1).map(num)])), seul = (e, i, f) => { const q = Q(e, i), l = q.c.filter(f); dit(l.length === 1 && l[0] === q.c[0], `${e} ${i} : ${l}`); };
  seul('indonesie', 'desert', v => cl[v][2] < 250); seul('indonesie', 'sud', v => cl[v][0] > cl[v][1]); seul('indonesie', 'egal', v => Math.abs(cl[v][0] - cl[v][1]) < 3); egal('indonesie', 'ecart', cl.Moscou[1] - cl.Moscou[0]);
  // les heures : décembre, heure d'hiver en Europe et en Amérique, heure d'été à Sydney
  const UTC = { 'Los Angeles': -8, 'New York': -5, Paris: 1, Tokyo: 9, Sydney: 11 }; G.FIGURES.heures.lignes.forEach(([v, h]) => dit(num(h) === 12 + UTC[v] - 1, 'heure de ' + v));
  egal('etats-unis', 'tokyo', UTC.Tokyo - UTC.Paris); dit(18 + UTC['New York'] - 1 === 12 && 10 + 8 + UTC['New York'] - 1 === 12, 'etats-unis New York'); egal('etats-unis', 'retour', 8 + 1 - UTC['Los Angeles']); egal('etats-unis', 'degres', 360 / 24); seul('etats-unis', 'demain', v => 15 + UTC[v] - 1 >= 24);
  egal('groenland', 'afrique', 30 / 2.2, 0.05);
  const lon = { Tokyo: 139.7, 'New Delhi': 77.2, Paris: 2.3, 'New York': -74 }; croit('nouvelle-zelande', 'lever', v => lon[v], -1);
  // qui touche quoi, sur la carte : les phrases des énigmes
  const borne = (a, b, d) => { const P1 = PAYS.filter(p => p.nom === a).flatMap(p => p.rings), P2 = PAYS.filter(p => p.nom === b).flatMap(p => p.rings); return P1.some(r => P2.some(s => { for (let i = 0; i < r.length; i += 2) for (let j = 0; j < s.length; j += 2) if (Math.hypot((r[i] - s[j]) * Math.cos(r[i + 1] / 10 * D), r[i + 1] - s[j + 1]) < d) return true; return false; })); };
  [['Nigeria', 'Bénin'], ['Nigeria', 'Cameroun'], ['Népal', 'Inde'], ['Népal', 'Chine'], ['États-Unis', 'Canada'], ['États-Unis', 'Mexique'], ['Équateur', 'Pérou'], ['Mongolie', 'Russie'], ['Mongolie', 'Chine']].forEach(([a, b]) => dit(borne(a, b, 1), `${a} touche ${b}`));

  // les premiers pas : deux animaux différents, visibles ensemble, dans le bon pays
  const lieux = Object.fromEntries(G.VOYAGE3.map(s => [s.animal, [s.lat, s.lon]])); lieux.renne = [66.5, 25.7];
  dit(G.VOYAGE3.length >= 5, 'premiers pas : au moins cinq étapes');
  for (const s of G.VOYAGE3) {
    const p = en(s.lat, s.lon); dit((p ? p.nom : null) === s.dans, `${s.id} : ${p && p.nom}`); dit(s.avec !== s.animal && lieux[s.avec] && ang([s.lat, s.lon], lieux[s.avec]) / D < 100, `${s.id} : ${s.avec} n'est pas visible avec`);
    dit(s.paire.autre !== s.animal && !!DESSINS.animaux[s.paire.autre] && !!DESSINS.animaux[s.animal] && !!DESSINS.objets[s.objet], `${s.id} : dessins`); dit(s.recit.split(' ').length <= 16 && s.paire.t.split(/\s/).length <= 8, `${s.id} : phrases courtes`);
  }
  // un seul des deux animaux répond à chaque devinette
  const TRAITS = { 'Qui est tout blanc ?': ['ours'], 'Qui a un très long cou ?': ['girafe'], 'Qui a une trompe ?': ['elephant'], 'Qui est noir et blanc ?': ['panda', 'manchot'], 'Qui fait de grands sauts ?': ['kangourou'], 'Qui a des ailes et des plumes ?': ['ara', 'manchot'] };
  G.VOYAGE3.forEach(s => { const l = TRAITS[s.paire.t.replace('\u00a0', ' ')] || []; dit(l.includes(s.animal) && !l.includes(s.paire.autre), `${s.id} : devinette`); });
  return tout.length;
};
