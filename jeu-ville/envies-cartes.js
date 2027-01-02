/* More ways to spend, and what one does without buying (ticket GR64). The rules and every number are in envies.js.
 *   mending or replacing: the strap of the bag is torn ; one mends it with the finger, stitch after stitch, or buys a new bag, or does neither. Then both ways are laid out over eight years.
 *   a lesson or an instrument: a lesson is paid each time and somebody shows a little phrase, which one plays back on five bars ; the instrument is paid once and is there every day, with nobody to show.
 *   without buying: what the journal of discoveries says one did for nothing, with the numbers, and « not at all » as an answer.
 * choix(o) → { autrement(), reparer(), musique(), instrument(), sans(), proposer(shop kind), get ouvert } ; o: { $, M, carte, bouton, fermer, garder, Son, niveau, age, garde, kit: the drawing card of sous-cartes.js,
 *   ou(shop kind): null or { ici, guider() }, jeu(folder): null or { titre, montrer() }, metiers: how many job days exist }. Nothing on the drawings is written in words ; nothing leaves the device. */
import { dit } from './monnaie.js?v=1'; import { dessins } from './sous-cartes.js?v=6';
import { SAC, MUSIQUE, SANS, MOTS_SANS, choixDe, panne, aLaLongue, sacDuJour, reglerSac, phrase, autantQue, sansArgent } from './envies.js?v=2';
const { min, max, floor, hypot, sin, PI } = Math, { trait, rd, bt, mot, nb, piece, argentDessin, gens, entre, dans, HABITS, ENCRE, W } = dessins, T2 = PI * 2;
// a year: a little calendar page
const an = (g, x, y, k = 1, c = '#fff') => { bt(g, x - 11 * k, y - 11 * k, 22 * k, 22 * k, c, 4, 2); bt(g, x - 11 * k, y - 11 * k, 22 * k, 7 * k, '#d8453b', 3, 2); };
const aiguille = (g, x, y, k = 1) => { g.beginPath(); g.moveTo(x - 16 * k, y + 12 * k); g.lineTo(x + 14 * k, y - 12 * k); g.lineWidth = 4 * k; g.strokeStyle = '#8b93a3'; g.stroke(); rd(g, x + 11 * k, y - 9.5 * k, 2.2 * k, '#fff'); g.beginPath(); g.moveTo(x + 11 * k, y - 9 * k); g.quadraticCurveTo(x + 24 * k, y + 6 * k, x + 4 * k, y + 14 * k); g.lineWidth = 2.5; g.strokeStyle = '#d8453b'; g.stroke(); };
const sac = (g, x, y, k = 1, c = '#4aa3a0', casse) => { g.beginPath(); g.arc(x, y - 30 * k, 22 * k, PI, casse ? PI * 1.62 : T2); g.lineWidth = 7 * k; g.strokeStyle = '#3d6f6c'; g.stroke(); if (casse) { g.beginPath(); g.moveTo(x + 22 * k, y - 30 * k); g.quadraticCurveTo(x + 40 * k, y - 34 * k, x + 38 * k, y - 8 * k); g.stroke(); } bt(g, x - 34 * k, y - 32 * k, 68 * k, 74 * k, c, 14 * k, 3); bt(g, x - 34 * k, y - 32 * k, 68 * k, 26 * k, '#3d8f8b', 12 * k, 3); bt(g, x - 8 * k, y - 12 * k, 16 * k, 12 * k, '#f2c94c', 3, 2); };

export function choix(o) {
  const { $, M, carte, bouton, Son } = o, { toile, ecrire, note, remplir } = o.kit, niv = () => min(2, o.niveau()), C = () => choixDe(M), somme = c => dit(c); let ouvert = null;
  const texteDe = (a, c, f, k) => { const q = bouton($('choix'), '', f), t = document.createElement('b'), p = document.createElement('small'); t.textContent = a; p.textContent = c; q.append(t, p); q.dataset.choix = k; };
  const INVENTE = 'Ces prix sont inventés pour le jeu.';
  // from the purse: each choice has its shop, and the way there is shown ; it can be made on the spot all the same
  function autrement() { ouvert = null; carte({ nom: 'Dépenser autrement', texte: 'On peut aussi payer pour faire durer une chose, ou pour apprendre.', classe: 'devises', suite: [['Continuer', () => o.garde.bourse(), true]] }); texteDe('Réparer ou remplacer', 'Au magasin de chaussures, on recoud aussi les sacs.', () => vers('chaussures', reparer), 0); texteDe('Une leçon ou un instrument', 'Au magasin de musique.', () => vers('musique', musique), 1); }
  function vers(K, f) { const m = o.ou && o.ou(K); if (!m || m.ici) return f(); ouvert = null; carte({ nom: 'Dépenser autrement', texte: K === 'musique' ? 'Cela se passe au magasin de musique. Tu peux aussi le faire ici.' : 'Cela se passe au magasin de chaussures. Tu peux aussi le faire ici.', suite: [['Montre-moi le chemin', () => { o.fermer(); m.guider(); }], ['Le faire ici', () => f(), true]] }); }

  /* Mending or replacing */
  function reparer() {
    const c = C(), n = niv(), ex = sacDuJour(c), P = panne(c.sac.k, n, ex ? 0 : c.sac.r), r0 = ex ? 0 : c.sac.r, N = SAC.annees, L = { reparer: aLaLongue(N, P.prix, 'reparer', r0), neuf: aLaLongue(N, P.prix, 'neuf') };
    const e = { phase: 'choix', P, ex, fait: null, i: 0, x: 0, y: 0, tenu: false, L }, TROUS = [0, 1, 2, 3, 4, 5].map(i => [150 + i * 60, i % 2 ? 252 : 188]);
    const v = { x: somme(P.prix), y: somme(P.neuf), n: P.tient, n2: P.ans };
    const fin = quoi => { e.fait = quoi; e.phase = 'bilan'; h.cv.dataset.phase = 'bilan'; h.cv.dataset.fait = '1'; h.cv.dataset.choix = quoi; if (!ex) { reglerSac(c, quoi); o.garder(); } Son.bruit('fete'); $('suite').textContent = '';
      const w = { a: somme(P.parAn[0]), b: somme(P.parAn[1]), n: N, t1: somme(L.reparer.total), t2: somme(L.neuf.total), x: v.x, y: v.y };
      ecrire(n < 1 ? remplir(quoi === 'reparer' ? 'C’est recousu, et c’est solide ! Tu as payé {x}. Un sac neuf aurait coûté {y}.' : 'Voilà ton sac neuf ! Tu as payé {y}. Le recoudre aurait coûté {x}.', w)
        : (quoi === 'reparer' ? 'C’est recousu. ' : 'Voilà ton sac neuf. ') + (P.peut ? remplir('Par année de sac, recoudre revenait à {x}, et le neuf à {y}.', { x: w.a, y: w.b }) + ' ' + (P.moins === 'neuf' ? 'Cette fois, la couture était chère : le neuf coûtait moins par année.' : 'Cette fois, recoudre coûtait moins par année.') + ' ' : '') + remplir('Sur {n} ans, en recousant tant que le tissu tient : {x}. En rachetant chaque fois : {y}.', { n: N, x: w.t1, y: w.t2 }));
      bouton($('suite'), 'Continuer', () => (o.ou && (o.ou('chaussures') || {}).ici ? o.fermer() : autrement())); if (ex) note('C’était pour s’exercer : ton porte-monnaie n’a pas bougé.'); };
    const payer = (s, g, q) => ex || o.garde.payer(s, g, q) || (ecrire(remplir('Il te manque des curios pour cela aujourd’hui : il en faut {x}. Tu peux choisir autre chose, ou rien.', { x: somme(s) })), false);
    const coudre = () => { if (e.phase !== 'choix' || !P.peut || !payer(P.prix, 'reparer', 'sac recousu')) return; e.phase = 'coudre'; h.cv.dataset.phase = 'coudre'; $('suite').textContent = ''; ecrire('Passe l’aiguille d’un trou à l’autre avec ton doigt, dans l’ordre, jusqu’au bout de la déchirure.'); };
    const neuf = () => { if (e.phase !== 'choix' || !payer(P.neuf, 'habits', 'sac neuf')) return; fin('neuf'); };
    const rien = () => { ouvert = null; carte({ nom: 'Réparer ou remplacer', texte: 'Tu gardes ton sac comme il est, avec un nœud à la bretelle. Cela ne coûte rien, et cela tient un moment.', suite: [['Continuer', () => o.fermer()]] }); };
    const pique = (x, y) => { if (e.phase !== 'coudre' || e.i >= TROUS.length) return; e.x = x; e.y = y; const t = TROUS[e.i]; if (!dans(x, y, t[0], t[1], 30)) return; e.i++; h.cv.dataset.points = e.i; Son.note && Son.note(MUSIQUE.notes[e.i % 5]); if (e.i >= TROUS.length) { e.tenu = false; setTimeout(() => { if (ouvert === h) fin('reparer'); }, 500); } };
    const sc = { nom: 'sac', e,
      bas(x, y) { e.tenu = true; pique(x, y); }, bouge(x, y) { if (e.tenu) pique(x, y); }, haut() { e.tenu = false; },
      aide(p) { if (e.phase !== 'coudre' || e.i >= TROUS.length) return null; const a = TROUS[max(0, e.i - 1)], b = TROUS[e.i]; return [entre(a[0], b[0], p), entre(a[1], b[1], p)]; },
      dessin(g) {
        if (e.phase === 'choix') { sac(g, 150, 230, 2.2, '#4aa3a0', true);
          const panneau = (y, icone, prix, ans, eteint) => { g.globalAlpha = eteint ? .35 : 1; bt(g, 318, y, 262, 128, '#fff', 14, 3); icone(366, y + 42); argentDessin(g, 470, y + 42, prix, 21); for (let i = 0; i < ans; i++) an(g, 350 + i * 34, y + 98, 1.15); mot(g, '× ' + ans, 350 + ans * 34 + 14, y + 99, 20); g.globalAlpha = 1; };
          panneau(40, (x, y) => aiguille(g, x, y, 1.5), P.prix, P.tient, !P.peut); panneau(200, (x, y) => sac(g, x, y + 8, .62, '#e0a254'), P.neuf, P.ans); return; }
        if (e.phase === 'coudre') { bt(g, 70, 130, 460, 180, '#3d8f8b', 26, 3); const ferme = e.i ? TROUS[e.i - 1][0] : 110;
          g.beginPath(); g.moveTo(110, 220); g.lineTo(ferme, 220); g.lineWidth = 3; g.strokeStyle = '#2a5f5c'; g.stroke(); if (e.i < TROUS.length) { g.beginPath(); g.moveTo(ferme, 220); g.quadraticCurveTo((ferme + 490) / 2, 196, 490, 220); g.quadraticCurveTo((ferme + 490) / 2, 244, ferme, 220); trait(g, '#1d2340'); }
          g.beginPath(); TROUS.slice(0, e.i).forEach((t, i) => i ? g.lineTo(t[0], t[1]) : g.moveTo(t[0], t[1])); if (e.i && e.i < TROUS.length && e.tenu) g.lineTo(e.x, e.y); g.lineWidth = 5; g.lineJoin = 'round'; g.strokeStyle = '#f2c94c'; g.stroke();
          TROUS.forEach((t, i) => { rd(g, t[0], t[1], i === e.i ? 13 : 8, i < e.i ? '#f2c94c' : '#fff', 2.5); if (i === e.i) rd(g, t[0], t[1], 20 + 3 * sin(performance.now() / 180), 0, 2); }); if (e.tenu && e.i < TROUS.length) aiguille(g, e.x + 10, e.y - 12, 1.3); mot(g, e.i + ' / ' + TROUS.length, 300, 350, 22); return; }
        // both ways over the years: what is paid, and when
        const rang = (y, cle, icone) => { const l = L[cle].l, choisi = e.fait === cle; bt(g, 14, y - 62, 572, 124, choisi ? '#fff' : '#efe2c4', 16, choisi ? 4 : 2); icone(50, y - 8); for (let i = 0; i < N; i++) an(g, 108 + i * 50, y + 34, .95, '#fff'); l.forEach(([t, q, c]) => { const x = 108 + t * 50; if (q === 'neuf') sac(g, x, y - 12, .34, '#e0a254'); else aiguille(g, x, y - 18, .8); mot(g, nb(c), x, y + 10, 16, '#b23a22'); }); mot(g, '= ' + nb(L[cle].total), 540, y - 6, 24, '#b23a22'); };
        rang(118, 'reparer', (x, y) => aiguille(g, x, y, 1.4)); rang(270, 'neuf', (x, y) => sac(g, x, y + 10, .6, '#e0a254')); mot(g, '1', 108, 366, 15); mot(g, String(N), 108 + (N - 1) * 50, 366, 15); g.beginPath(); g.moveTo(124, 366); g.lineTo(108 + (N - 1) * 50 - 16, 366); g.lineWidth = 2; g.strokeStyle = '#b9b1a0'; g.stroke();
      } };
    const h = ouvert = toile('Réparer ou remplacer', !P.peut ? remplir('Cette bretelle a déjà été recousue deux fois : le tissu est usé, une couture ne tiendrait plus. Un sac neuf coûte {y}. Le prends-tu ?', v) : n < 1 ? remplir('Aïe, la bretelle de ton sac s’est déchirée ! La recoudre coûte {x}. Un sac neuf coûte {y}. Que choisis-tu ?', v) : remplir('La bretelle de ton sac s’est déchirée. La recoudre : {x}, et le sac tient encore {n} ans. Un sac neuf : {y}, pour {n2} ans. Que choisis-tu ?', v),
      [...(P.peut ? [['Je la recouds', coudre]] : []), ['Un sac neuf', neuf, P.peut], ['Ni l’un ni l’autre', rien, true]], sc); h.cv.dataset.phase = 'choix'; h.coudre = coudre; h.neuf = neuf; h.TROUS = TROUS;
    if (ex) note('Ton sac va bien aujourd’hui. Voici celui d’un autre client : tu aides à l’atelier, pour t’exercer, sans curios.'); note(INVENTE + (n ? ' En vrai, on compare de la même façon : le prix, et le temps que la chose tiendra.' : '')); return h;
  }

  /* A lesson, or an instrument */
  const LAMES = [0, 1, 2, 3, 4].map(i => [120 + i * 90, 250, 70, 150 - i * 14]), lameA = (x, y) => LAMES.findIndex(l => Math.abs(x - l[0]) <= l[2] / 2 + 8 && y >= l[1] - l[3] / 2 - 10 && y <= l[1] + l[3] / 2 + 10);
  const lames = (g, allume, t) => { bt(g, 60, 236, 480, 10, '#9a6a3c', 5, 2); bt(g, 60, 262, 480, 10, '#9a6a3c', 5, 2); LAMES.forEach((l, i) => { const a = i === allume; bt(g, l[0] - l[2] / 2, l[1] - l[3] / 2 - (a ? 5 : 0), l[2], l[3], HABITS[i], 10, a ? 5 : 3); if (a) rd(g, l[0], l[1] - 5, 12 + 5 * sin(t * 14), '#fff', 2); rd(g, l[0], l[1] - l[3] / 2 + 14, 4, ENCRE); rd(g, l[0], l[1] + l[3] / 2 - 14, 4, ENCRE); }); };
  const suiteJeu = d => { const j = o.jeu && o.jeu(d); if (j) { const q = bouton($('suite'), '', () => j.montrer(), true); q.textContent = j.titre; q.dataset.jeu = d; } };
  function musique() {
    const c = C(), n = niv(), e = { phase: 'choix', phr: phrase(c.lecons, n), i: 0, t: 0, allume: -1, faux: 0, joue: 0 }, A = autantQue();
    const v = { x: somme(MUSIQUE.lecon), y: somme(MUSIQUE.instrument), n: A };
    const lecon = () => { if (e.phase !== 'choix') return; if (!o.garde.payer(MUSIQUE.lecon, 'culture', 'leçon de musique')) return ecrire(remplir('Il te manque des curios pour une leçon aujourd’hui : il en faut {x}.', v)); e.phase = 'ecoute'; e.t = -.6; e.i = 0; h.cv.dataset.phase = 'ecoute'; $('suite').textContent = ''; ecrire('Écoute et regarde : la professeure joue un petit air. Ensuite, c’est à toi.'); };
    const acheter = () => { if (e.phase !== 'choix' || c.instrument) return; if (!o.garde.payer(MUSIQUE.instrument, 'culture', 'instrument')) return ecrire(remplir('Il te manque des curios pour cet instrument : il en faut {y}. On peut mettre de côté, pièce après pièce.', v)); c.instrument = 1; o.garder(); Son.bruit('fete'); instrument(true); };
    const fini = () => { c.lecons++; o.garder(); e.phase = 'fini'; h.cv.dataset.phase = 'fini'; h.cv.dataset.fait = '1'; Son.bruit('fete'); const w = { n: c.lecons, x: somme(c.lecons * MUSIQUE.lecon), y: v.y };
      ecrire((n < 1 ? 'Bravo, tu sais jouer cet air !' : remplir(c.lecons > 1 ? 'Tu sais jouer cet air. Tes {n} leçons ont coûté {x} en tout.' : 'Tu sais jouer cet air. Ta leçon a coûté {x}.', w)) + ' ' + (c.instrument ? 'Avec ton instrument, tu peux le rejouer quand tu veux, sans rien payer.' : 'Sans instrument, tu ne pourras le rejouer qu’à la prochaine leçon.'));
      $('suite').textContent = ''; if (c.instrument) bouton($('suite'), 'Jouer de mon instrument', () => instrument()); suiteJeu('jeu-melodies'); bouton($('suite'), 'Continuer', () => o.fermer(), true); };
    const sc = { nom: 'lecon', e,
      bas(x, y) { if (e.phase !== 'joue') return; const k = lameA(x, y); if (k < 0) return; Son.note && Son.note(MUSIQUE.notes[k]); e.allume = k; e.joue = .25; if (k === e.phr[e.i]) { e.i++; h.cv.dataset.i = e.i; if (e.i >= e.phr.length) fini(); } else { e.faux++; h.cv.dataset.faux = e.faux; e.phase = 'ecoute'; e.t = -1; e.i = 0; h.cv.dataset.phase = 'ecoute'; ecrire('Ce n’était pas cette lame. Écoute encore, et regarde laquelle s’allume.'); } },
      pas(dt) { if (e.joue > 0 && (e.joue -= dt) <= 0 && e.phase !== 'ecoute') e.allume = -1; if (e.phase !== 'ecoute') return; const a = floor(e.t / .6); e.t += dt; const b = floor(e.t / .6); if (e.t < 0) { if (e.joue <= 0) e.allume = -1; return; } if (b !== a || a < 0) { if (b < e.phr.length) { e.allume = e.phr[b]; Son.note && Son.note(MUSIQUE.notes[e.phr[b]]); } else { e.allume = -1; e.phase = 'joue'; e.i = 0; h.cv.dataset.phase = 'joue'; ecrire('À toi : touche les lames dans le même ordre.'); } } else if (e.t % .6 > .45) e.allume = -1; },
      aide(p) { if (e.phase !== 'joue') return null; const l = LAMES[e.phr[e.i]]; return [l[0], l[1] + 20 * sin(p * T2)]; },
      dessin(g, t) {
        if (e.phase === 'choix') { bt(g, 20, 20, 270, 170, '#fff', 14, 3); gens(g, 70, 96, '#7d5bd0', 1.1); rd(g, 118, 74, 7, ENCRE); g.beginPath(); g.moveTo(124, 74); g.lineTo(124, 46); g.lineTo(140, 52); g.lineWidth = 3.5; g.strokeStyle = ENCRE; g.stroke(); argentDessin(g, 210, 80, MUSIQUE.lecon, 24); if (c.lecons) mot(g, '× ' + c.lecons, 70, 160, 20);
          bt(g, 310, 20, 270, 170, c.instrument ? '#dff0df' : '#fff', 14, 3); [0, 1, 2, 3, 4].forEach(i => bt(g, 334 + i * 22, 100 - (50 - i * 5) / 2, 17, 50 - i * 5, HABITS[i], 4, 2)); if (c.instrument) { g.beginPath(); g.moveTo(480, 82); g.lineTo(496, 98); g.lineTo(528, 62); g.lineWidth = 7; g.strokeStyle = '#1f7a45'; g.stroke(); } else argentDessin(g, 510, 80, MUSIQUE.instrument, 24);
          if (n) { for (let i = 0; i < A; i++) piece(g, 70 + i * 44, 270, 18, MUSIQUE.lecon); mot(g, '=', 70 + A * 44 + 6, 270, 28); argentDessin(g, 70 + A * 44 + 60, 270, MUSIQUE.instrument, 20); for (let i = 0; i < A; i++) mot(g, String(i + 1), 70 + i * 44, 304, 14, '#7a7466'); } else lames(g, -1, t); return; }
        lames(g, e.allume, t); gens(g, 70, 90, '#7d5bd0', 1.1); e.phr.forEach((k, i) => rd(g, 300 - (e.phr.length - 1) * 21 + i * 42, 90, 15, (e.phase === 'ecoute' ? i <= floor(e.t / .6) && e.t >= 0 : i < e.i) ? HABITS[k] : '#fff', 3));
      } };
    const h = ouvert = toile('Une leçon ou un instrument', c.instrument ? remplir(n < 1 ? 'Tu as ton instrument. Une leçon coûte {x} : on t’y montre un nouvel air.' : 'Tu as ton instrument, payé une fois. Une leçon coûte {x} chaque fois : on t’y montre un nouvel air.', v) : remplir(n < 1 ? 'Une leçon coûte {x} : on te montre un air. L’instrument coûte {y} : il est à toi pour toujours. Que choisis-tu ?' : 'Une leçon coûte {x}, chaque fois, et quelqu’un te montre un air.' + ' ' + 'Cet instrument coûte {y}, une seule fois, autant que {n} leçons.' + ' ' + 'Il est là tous les jours, mais personne ne te montre. Que choisis-tu ?', v),
      [['Un cours de musique', lecon], ...(c.instrument ? [['Jouer de mon instrument', () => instrument(), true]] : [['L’instrument', acheter, true]]), ['Ni l’un ni l’autre', () => o.fermer(), true]], sc); h.cv.dataset.phase = 'choix'; h.LAMES = LAMES;
    note(INVENTE + ' Les petits airs aussi.'); return h;
  }
  // one's own instrument: free, every day ; the air of the last lesson can be heard again
  function instrument(neuf) {
    const c = C(), n = niv(); if (!c.instrument) return musique(); const e = { phase: 'libre', notes: 0, allume: -1, joue: 0, phr: c.lecons ? phrase(c.lecons - 1, n) : null, t: 9, i: 0 };
    const sc = { nom: 'instrument', e,
      bas(x, y) { const k = lameA(x, y); if (k < 0) return; Son.note && Son.note(MUSIQUE.notes[k]); e.allume = k; e.joue = .25; e.notes++; h.cv.dataset.notes = e.notes; if (e.notes === 5) h.cv.dataset.fait = '1'; },
      pas(dt) { if (e.joue > 0 && (e.joue -= dt) <= 0) e.allume = -1; if (!e.phr || e.t >= e.phr.length * .6) return; const a = floor(e.t / .6); e.t += dt; const b = floor(e.t / .6); if (e.t >= 0 && (b !== a || e.t - dt < 0) && b < e.phr.length) { e.allume = e.phr[b]; e.joue = .4; Son.note && Son.note(MUSIQUE.notes[e.phr[b]]); } },
      aide(p) { if (e.notes) return null; const l = LAMES[floor(p * 5) % 5]; return [l[0], l[1]]; },
      dessin(g, t) { lames(g, e.allume, t); for (let i = 0; i < min(e.notes, 24); i++) { const x = 40 + (i % 12) * 46, y = 50 + floor(i / 12) * 50; rd(g, x, y + 14, 7, ENCRE); g.beginPath(); g.moveTo(x + 6, y + 14); g.lineTo(x + 6, y - 12); g.lineWidth = 3; g.strokeStyle = ENCRE; g.stroke(); } } };
    const v = { y: somme(MUSIQUE.instrument), n: autantQue() };
    const h = ouvert = toile('Mon instrument', neuf ? remplir(n < 1 ? 'Il est à toi ! Touche les lames, et invente ton air.' : 'Il est à toi : {y}, une fois pour toutes, autant que {n} leçons. Personne ne te montre d’air : tu cherches toi-même, aussi longtemps que tu veux.', v) : 'Ton instrument est là tous les jours, sans rien payer. Touche les lames, et invente ton air.',
      [...(e.phr ? [['Réentendre l’air de ma leçon', () => { e.t = -.3; }, true]] : []), ['Un cours de musique', () => musique(), true], ['Continuer', () => o.fermer(), true]], sc); h.cv.dataset.phase = 'libre'; h.LAMES = LAMES; suiteJeu('jeu-instruments'); if (neuf) note(INVENTE); return h;
  }

  /* Without buying anything: what was done, with its numbers */
  function sans() {
    const n = o.niveau(), P = sansArgent(M.faits, n, o.metiers || 17), dire = (t, w) => { for (const k in w) t = t.replace('{' + k + '}', k === 'k' ? SANS[w[k]][0] : w[k]); return t; }; ouvert = null;
    if (P.manque) { carte({ nom: 'Sans rien acheter', texte: n ? 'Il me faut au moins {n} choses de plus pour dire quelque chose : aider quelqu’un, visiter, essayer un métier. Avec trop peu de chiffres, on se trompe.'.replace('{n}', P.manque) : 'Aide quelqu’un, visite, essaie un métier : ensuite, je te dirai ce que tu aimes faire.', suite: [['Continuer', () => o.garde.bourse()]] }); return; }
    const id = P.mots[0][0]; carte({ nom: 'Sans rien acheter', texte: dire(MOTS_SANS[id][n ? 1 : 0], P.mots[0][1]) }); const d = document.createElement('div'); d.className = 'note envies sans'; const m = P.parts[0][1] || 1;
    P.parts.forEach(([k, c]) => { const l = document.createElement('p'), t = document.createElement('span'), i = document.createElement('i'), u = document.createElement('u'), x = document.createElement('em'); l.dataset.k = k; t.textContent = SANS[k][0]; i.style.width = max(4, c / m * 100) + '%'; i.style.background = SANS[k][1]; x.textContent = n ? String(c) : ''; x.setAttribute('translate', 'no'); u.appendChild(i); l.append(t, u, x); d.appendChild(l); });
    P.mots.slice(1).forEach(([q, w]) => { const b = document.createElement('b'); b.textContent = dire(MOTS_SANS[q][n ? 1 : 0], w); d.appendChild(b); }); $('texte').after(d); if (o.age() < 9) Son.dire($('texte').textContent);
    const repondre = oui => { (M.avis || (M.avis = {}))['sans-' + id] = oui ? 1 : -1; o.garder(); carte({ nom: 'Sans rien acheter', texte: oui ? MOTS_SANS[id][2] : 'Tu as raison de le dire : je ne vois que ce que tu as fait dans cette ville, pas tout ce que tu fais, ni pourquoi.', suite: [['Continuer', () => o.fermer()]] }); };
    bouton($('suite'), 'C’est bien vu', () => repondre(true)); bouton($('suite'), 'Pas du tout', () => repondre(false), true); note(n ? 'Ce sont tes découvertes dans la ville, chacune comptée une fois. Cela ne dit pas qui tu es, et cela reste sur cet appareil.' : 'Demain, ce sera peut-être autre chose !');
  }
  return { autrement, vers, reparer, musique, instrument, sans, proposer: K => K === 'chaussures' ? [['Réparer ou remplacer', () => reparer(), true]] : K === 'musique' ? [['Une leçon ou un instrument', () => musique(), true]] : [], get ouvert() { return ouvert; }, get M() { return M; } };
}
