/* At the restaurant: knife, fork and spoon, by gesture (ticket GR76, point 1). Nothing is a list of orders: the finger tries, the table answers.
 *   choisir(k): the youngest pick the tool for a soup, for peas, for a cooked carrot (spoon for what runs, fork for what one pricks, knife for what resists) ; a wrong tool shows why, and goes back.
 *   couper(carotte): the fork is planted and holds ; the knife cuts only while it goes to and fro ; without the fork the piece slides ; a piece too big does not fit in the mouth.
 *   passer(): the knife is turned by a touch and slid on the table, handle first.   poser(): the knife is laid on the plate, its edge inwards.
 * Left-handed: « Changer de main » swaps the two sides, and the card says both are right.
 * couverts(o) → { ouvrir(), choisir, couper, passer, poser, proposer(K), get ouvert } ; o: { $, M, bouton, garder, Son, niveau, gagner, kit: the canvas kit of sous-cartes.js, retour() }. */
import { dessins } from './sous-cartes.js?v=6';
const { min, max, abs, sin, PI, hypot } = Math, { rd, bt, trait, entre, dans, ENCRE, HABITS } = dessins, ACIER = '#d5d9e2', MANCHE = '#8a5a34', PEAU = '#f3cfa6', T2 = PI * 2;
const outil = (g, x, y, a, k, f) => { g.save(); g.translate(x, y); g.rotate(a); g.scale(k, k); f(); g.restore(); }, ovale = (g, x, y, rx, ry, c, bord) => { g.beginPath(); g.ellipse(x, y, rx, ry, 0, 0, T2); trait(g, c, bord); };
// each tool is drawn from its working end: the tips of the fork, the middle of the blade, the hollow of the spoon ; the handle goes down
const fourchette = (g, x, y, a = 0, k = 1) => outil(g, x, y, a, k, () => { [-9, 0, 9].forEach(d => bt(g, d - 2.5, 0, 5, 28, ACIER, 2, 2)); bt(g, -12, 22, 24, 16, ACIER, 6, 2.5); bt(g, -5, 36, 10, 74, MANCHE, 5, 2.5); });
const couteau = (g, x, y, a = 0, k = 1, cote = 1) => outil(g, x, y, a, k, () => { bt(g, -8, -46, 16, 86, ACIER, 8, 2.5); g.beginPath(); for (let i = 0; i <= 12; i++) g.lineTo(cote * (i % 2 ? 12 : 8), -34 + i * 5.5); g.lineWidth = 2.5; g.strokeStyle = ENCRE; g.stroke(); bt(g, -7, 38, 14, 56, MANCHE, 6, 2.5); });
const cuillere = (g, x, y, a = 0, k = 1, plein) => outil(g, x, y, a, k, () => { bt(g, -5, 16, 10, 80, MANCHE, 5, 2.5); ovale(g, 0, 0, 15, 21, ACIER, 2.5); if (plein) ovale(g, 0, 0, 10, 15, plein); });
const OUTILS = { cuillere, fourchette, couteau };
const tete = (g, x, y, miam) => { rd(g, x, y, 42, PEAU, 3); rd(g, x - 15, y - 8, 4, ENCRE); rd(g, x + 15, y - 8, 4, ENCRE); if (miam > 0) { g.beginPath(); g.arc(x, y + 10, 16 + 3 * sin(miam * 14), .15 * PI, .85 * PI); g.lineWidth = 4; g.strokeStyle = ENCRE; g.stroke(); rd(g, x - 26, y + 8, 6, '#f0a58f'); rd(g, x + 26, y + 8, 6, '#f0a58f'); } else ovale(g, x, y + 18, 15, 11, '#8a2f33', 2.5); };
const assiette = (g, x, y, rx, ry) => { ovale(g, x, y, rx, ry, '#fffaf0', 3); ovale(g, x, y, rx * .8, ry * .78, 0, 1.5); };
const BOUCHE = [300, 66], MAX = 70;

export function couverts(o) {
  const { $, M, bouton, Son } = o, { toile, ecrire, note } = o.kit, niv = () => min(2, o.niveau()); let ouvert = null;
  const suite = l => { $('suite').textContent = ''; l.forEach(([t, f, p]) => bouton($('suite'), t, f, p)); }, VRAI = 'En vrai : un couteau à bout rond, et un grand près de toi.';

  /* Which tool ? (the youngest) */
  const PLATS = [{ ok: { cuillere: 'La cuillère garde la soupe dans son creux.' }, non: { fourchette: 'La soupe coule entre les dents de la fourchette. Essaie un autre couvert.', couteau: 'Le couteau est plat : la soupe ne tient pas dessus. Essaie un autre couvert.' }, mot: 'Voici de la soupe. Avec quoi la manges-tu ? Glisse le couvert vers le bol.', c: '#f08a2c' },
    { ok: { fourchette: 'La fourchette ramasse les petits pois.', cuillere: 'Avec la cuillère aussi, on y arrive.' }, non: { couteau: 'Les petits pois roulent : le couteau ne les attrape pas. Essaie un autre couvert.' }, mot: 'Voici des petits pois. Avec quoi les manges-tu ?', c: '#58a65c' },
    { ok: { fourchette: 'Il en faut deux : la fourchette tient la carotte, le couteau la coupe.', couteau: 'Il en faut deux : la fourchette tient la carotte, le couteau la coupe.' }, non: { cuillere: 'La carotte est trop grosse pour la cuillère. Essaie un autre couvert.' }, mot: 'Voici une carotte cuite, entière. Elle est trop grosse pour ta bouche. Que te faut-il ?', c: '#f08a2c' }];
  function choisir(k = 0) {
    const P = PLATS[k], NOMS = ['cuillere', 'fourchette', 'couteau'], REPOS = i => [170 + i * 130, [277, 260, 279][i]], e = { k, tenu: -1, x: 0, y: 0, bon: '', t: 0, faux: 0 };
    const sc = { nom: 'couvert', e,
      bas(x, y) { if (e.bon) return; const i = [0, 1, 2].find(j => abs(x - REPOS(j)[0]) < 50 && y > 240); if (i !== undefined) { e.tenu = i; e.x = x; e.y = y - 30; } },
      bouge(x, y) { if (e.tenu >= 0) { e.x = x; e.y = y - 30; } },
      haut() { const i = e.tenu; e.tenu = -1; if (i < 0 || !dans(e.x, e.y, 300, 172, 120)) return; const q = NOMS[i]; if (P.ok[q]) { e.bon = q; e.t = 0; h.cv.dataset.bon = q; Son.bruit('juste'); return ecrire(P.ok[q]); } e.faux++; h.cv.dataset.faux = e.faux; Son.bruit('non'); ecrire(P.non[q]); },
      pas(dt) { if (!e.bon) return; e.t += dt; if (e.t > (k < 2 ? 3.2 : 3.6)) { e.bon = ''; if (k < 2) choisir(k + 1); else couper(true); } },
      aide(p) { return e.bon ? null : [entre(REPOS(1)[0], 300, p), entre(REPOS(1)[1] + 40, 190, p)]; },
      dessin(g) { tete(g, BOUCHE[0], BOUCHE[1] - 8, e.bon && k < 2 && e.t > 1.5 ? e.t : 0);
        if (k < 1) { ovale(g, 300, 176, 112, 44, '#fffaf0', 3); ovale(g, 300, 170, 96, 32, P.c, 2); } else { assiette(g, 300, 176, 130, 46); if (k < 2) for (let i = 0; i < 14; i++) rd(g, 236 + (i * 37) % 130, 162 + (i * 23) % 30, 7, P.c, 1.5); else { [-10, 0, 10].forEach(d => ovale(g, 208, 176 + d, 12, 5, '#58a65c', 2)); g.beginPath(); g.moveTo(215, 158); g.lineTo(385, 170); g.lineTo(385, 182); g.lineTo(215, 194); g.closePath(); g.lineJoin = 'round'; trait(g, P.c, 3); } }
        NOMS.forEach((q, i) => { if (i === e.tenu) return; const a = e.bon === q && k < 2 ? min(1, e.t / 1.4) : 0, [x, y] = REPOS(i); if (e.bon === q && k < 2 && e.t > 1.5) return; OUTILS[q](g, entre(e.bon === q ? 300 : x, 300, a), entre(e.bon === q ? 172 : y, BOUCHE[1] + 14, a), 0, 1.2, q === 'cuillere' ? (a ? P.c : 0) : 1); if (a && q === 'fourchette') rd(g, 300, entre(172, BOUCHE[1] + 14, a), 7, P.c, 1.5); });
        if (e.tenu >= 0) OUTILS[NOMS[e.tenu]](g, e.x, e.y, 0, 1.3, NOMS[e.tenu] === 'cuillere' ? 0 : 1); } };
    const h = ouvert = toile('À table !', P.mot, [['Plus tard', () => o.retour(), true]], sc); h.cv.dataset.phase = 'choix' + k; h.REPOS = REPOS; if (k > 1) note(VRAI); return h;
  }

  /* Hold with the fork, cut with the knife */
  function couper(carotte) {
    const n = niv(), G = M.gaucher ? -1 : 1, X = x => 300 + (x - 300) * G, FR = [X(66), 236], KR = [X(534), 262], Y = 236, besoin = carotte ? 2 : 3, effort = carotte ? 150 : 260, COUL = carotte ? '#f08a2c' : '#e2b25c';
    const e = { phase: 'coupe', segs: [carotte ? [195, 405] : [175, 425]], f: [...FR], k: [...KR], plante: null, porte: -1, tenu: '', dx: 0, dy: 0, cx: null, prog: 0, gliss: 0, gs: -1, immobile: 0, bouchees: 0, miam: 0, dit: '', aide: 0, coupes: 0, glisses: 0, gros: 0 };
    const seg = x => e.segs.findIndex(([a, b]) => x >= a && x <= b), dire = (cle, t) => { if (e.dit === cle) return; e.dit = cle; h.cv.dataset.dit = cle; ecrire(t); }, maj = () => { const d = h.cv.dataset; d.segs = e.segs.length; d.bouchees = e.bouchees; d.plante = e.plante === null ? '' : Math.round(e.plante); d.coupes = e.coupes; };
    const fini = () => { e.phase = 'fin'; h.cv.dataset.phase = 'fin'; h.cv.dataset.fait = '1'; Son.bruit('fete'); if (!e.aide && o.gagner) o.gagner('couverts-' + (carotte ? 0 : 1), n); ecrire(carotte ? 'Tu sais couper : la fourchette tient, le couteau va et vient.' : 'Tu sais couper : la fourchette tient, le couteau va et vient, et les bouchées sont à la taille de ta bouche.'); suite(carotte ? [['Recommencer', () => choisir(0)], ['Continuer', () => o.retour(), true]] : [['Continuer', () => passer()], ['Plus tard', () => o.retour(), true]]); };
    const sc = { nom: 'couper', e,
      bas(x, y) { if (e.phase !== 'coupe') return; const pf = abs(x - e.f[0]) < 34 && y > e.f[1] - 18 && y < e.f[1] + 116, pk = abs(x - e.k[0]) < 34 && y > e.k[1] - 56 && y < e.k[1] + 100; e.tenu = pf && (!pk || abs(x - e.f[0]) <= abs(x - e.k[0])) ? 'f' : pk ? 'k' : ''; if (!e.tenu) return; const t = e.tenu === 'f' ? e.f : e.k; e.dx = x - t[0]; e.dy = y - t[1]; e.immobile = 0; if (e.tenu === 'f') e.porte = e.plante === null ? -1 : seg(e.plante); },
      bouge(x, y) { if (e.tenu === 'f') { e.f = [x - e.dx, y - e.dy]; return; } if (e.tenu !== 'k') return; const kx = x - e.dx, ky = y - e.dy, d = ky - e.k[1]; e.k = [kx, ky]; const s = abs(ky - Y) < 64 ? e.segs.findIndex(([a, b]) => kx > a + 10 && kx < b - 10) : -1; if (s < 0) return; if (abs(d) > .5) e.immobile = 0;
        if (e.plante === null || seg(e.plante) !== s) { e.gs = s; e.gliss = max(-46, min(46, e.gliss + d)); if (abs(e.gliss) > 20 && e.dit !== 'glisse') { e.glisses++; h.cv.dataset.glisses = e.glisses; Son.bruit('boing'); dire('glisse', 'Ça glisse ! Sans la fourchette, le morceau s’en va. Plante-la d’abord dans ce morceau.'); } return; }
        if (e.cx === null || abs(kx - e.cx) > 26) { e.cx = kx; e.prog = 0; } const av = e.prog; e.prog += abs(d) / effort; if (Math.floor(av * 6) !== Math.floor(e.prog * 6)) Son.bruit('pas');
        if (e.prog >= 1) { const [a, b] = e.segs[s]; e.segs.splice(s, 1, [a, e.cx - 2], [e.cx + 2, b]); e.cx = null; e.prog = 0; e.coupes++; e.dit = ''; Son.bruit('juste'); maj(); dire('coupe', 'Coupé ! Avec la fourchette, porte le morceau à ta bouche.'); } },
      haut() { const t = e.tenu; e.tenu = ''; if (t === 'k') { e.k = [...KR]; e.cx = null; e.prog = 0; return; } if (t !== 'f') return; const [x, y] = e.f, p = e.porte; e.porte = -1;
        if (dans(x, y, BOUCHE[0], BOUCHE[1], 66) && p >= 0) { const [a, b] = e.segs[p]; if (b - a > MAX) { e.gros++; h.cv.dataset.gros = e.gros; Son.bruit('non'); e.f = [e.plante, Y]; e.dit = ''; return dire('gros', 'Ce morceau est trop gros pour ta bouche. Coupe-le plus petit.'); } e.segs.splice(p, 1); e.plante = null; e.f = [...FR]; e.bouchees++; e.miam = 1.6; e.dit = ''; Son.bruit('juste'); maj(); if (e.bouchees < besoin && e.segs.length) dire('miam', 'Miam ! Encore une bouchée.'); return; }
        const s = abs(y - Y) < 58 ? seg(x) : -1; if (s >= 0) { const [a, b] = e.segs[s]; e.plante = max(a + 8, min(b - 8, x)); e.f = [e.plante, Y]; Son.bruit('pas'); maj(); if (!e.coupes) dire('plante', 'La fourchette tient. Maintenant, fais aller et venir le couteau.'); return; } e.f = e.plante === null ? [...FR] : [e.plante, Y]; },
      pas(dt) { if (e.miam > 0) { e.miam -= dt; if (e.miam <= 0 && e.phase === 'coupe' && (e.bouchees >= besoin || !e.segs.length)) fini(); } if (e.tenu !== 'k') e.gliss *= .8; else if (abs(e.k[1] - Y) < 64 && seg(e.k[0]) >= 0 && e.plante !== null) { e.immobile += dt; if (e.immobile > 1.2 && e.prog < .3) dire('appuie', 'Appuyer ne coupe presque pas. Fais aller et venir le couteau, comme une scie.'); } },
      aide(p) { if (e.phase !== 'coupe') return null; if (e.plante === null) return [entre(FR[0], 300, p), entre(FR[1] + 40, Y + 30, p)]; const s = seg(e.plante), [a, b] = e.segs[s]; if (b - a > MAX) { const x = e.plante + (e.plante - a > b - e.plante ? -1 : 1) * 45; return [max(a + 14, min(b - 14, x)), Y + 40 * sin(p * T2)]; } return [entre(e.plante, BOUCHE[0], p), entre(Y + 40, BOUCHE[1] + 40, p)]; },
      dessin(g) { tete(g, BOUCHE[0], BOUCHE[1] - 8, e.miam); assiette(g, 300, Y + 6, 188, 88);
        e.segs.forEach(([a, b], i) => { const port = i === e.porte && e.tenu === 'f', ox = port ? e.f[0] - e.plante : 0, oy = (port ? e.f[1] - Y : 0) + (i === e.gs ? e.gliss : 0); if (carotte && a === 195) [-11, 0, 11].forEach(d => ovale(g, a + ox - 8, Y + oy + d, 13, 5, '#58a65c', 2)); bt(g, a + ox, Y - 22 + oy, b - a, 44, COUL, 10, 2.5); if (!carotte) for (let x = Math.ceil((a + 8) / 17) * 17; x < b - 6; x += 17) rd(g, x + ox, Y + ((x * 13) % 31) - 15 + oy, 3, x % 2 ? '#58a65c' : '#d8453b'); });
        if (e.cx !== null && e.prog > 0) { g.beginPath(); g.moveTo(e.cx, Y - 22); g.lineTo(e.cx, Y - 22 + 44 * min(1, e.prog)); g.lineWidth = 4; g.strokeStyle = ENCRE; g.stroke(); }
        fourchette(g, e.f[0], e.f[1], 0, 1); couteau(g, e.k[0], e.k[1], 0, 1, -G); } };
    const h = ouvert = toile('Couteau et fourchette', carotte ? 'Plante la fourchette dans la carotte. Puis fais aller et venir le couteau.' : 'Voici une galette de légumes, trop grande pour une bouchée. Plante la fourchette pour la tenir, puis fais aller et venir le couteau, comme une scie.',
      [['Changer de main', () => { M.gaucher = !M.gaucher; o.garder(); couper(carotte); ecrire('Fourchette à gauche ou à droite : les deux sont justes. Choisis la main qui te va.'); }, true], ['Plus tard', () => o.retour(), true]], sc); h.cv.dataset.phase = 'coupe'; h.FR = FR; h.KR = KR; h.Y = Y; maj(); note(VRAI); return h;
  }

  /* Passing the knife: handle first, on the table */
  function passer() {
    const D = [170, 250], e = { phase: 'passe', k: [...D], sens: 1, a: PI / 2, tenu: false, b: [0, 0], boug: 0, faux: 0, recule: 0 };
    const sc = { nom: 'passer', e,
      bas(x, y) { if (e.phase === 'passe' && dans(x, y, e.k[0], e.k[1], 75)) { e.tenu = true; e.b = [x - e.k[0], y - e.k[1]]; e.boug = 0; e.px = x; e.py = y; } },
      bouge(x, y) { if (!e.tenu) return; e.boug += hypot(x - e.px, y - e.py); e.px = x; e.py = y; if (e.boug > 10) e.k = [x - e.b[0], max(210, min(330, y - e.b[1]))]; },
      haut() { if (!e.tenu) return; e.tenu = false; if (e.boug <= 10) { e.sens = -e.sens; h.cv.dataset.sens = e.sens; Son.bruit('pas'); return; } if (e.k[0] < 400) { e.k = [...D]; return; }
        if (e.sens > 0) { e.faux++; h.cv.dataset.faux = e.faux; e.recule = 1; e.k = [...D]; Son.bruit('non'); return ecrire('La lame arrive en premier : ton ami ne sait pas où prendre le couteau. Touche-le pour le tourner, le manche vers ton ami.'); }
        e.phase = 'fin'; h.cv.dataset.phase = 'fin'; h.cv.dataset.fait = '1'; e.k = [420, 250]; Son.bruit('juste'); ecrire('Le manche d’abord : ton ami prend le couteau sans toucher la lame.'); suite([['Continuer', () => poser()], ['Plus tard', () => o.retour(), true]]); },
      pas(dt) { const but = e.sens > 0 ? PI / 2 : -PI / 2; e.a += (but - e.a) * min(1, dt * 10); if (e.recule > 0) e.recule -= dt; },
      aide(p) { return e.phase !== 'passe' ? null : e.sens > 0 ? [D[0], D[1]] : [entre(D[0], 450, p), D[1]]; },
      dessin(g) { bt(g, 20, 190, 560, 170, '#e8c79a', 18, 3); assiette(g, 110, 320, 62, 24); dessins.gens(g, 100, 160, HABITS[2], 1.5); dessins.gens(g, 520, 160, HABITS[1], 1.5); g.beginPath(); g.moveTo(506, 190); g.lineTo(e.recule > 0 ? 512 : 484, e.recule > 0 ? 214 : 244); g.lineWidth = 12; g.lineCap = 'round'; g.strokeStyle = HABITS[1]; g.stroke(); g.lineCap = 'butt'; rd(g, e.recule > 0 ? 512 : 484, e.recule > 0 ? 216 : 248, 14, PEAU, 2.5); couteau(g, e.k[0], e.k[1], e.a, 1, 1); } };
    const h = ouvert = toile('Passer le couteau', 'Ton ami te demande le couteau. Touche le couteau pour le tourner, puis glisse-le vers ton ami, sur la table.', [['Plus tard', () => o.retour(), true]], sc); h.cv.dataset.phase = 'passe'; h.cv.dataset.sens = 1; h.D = D; return h;
  }

  /* The meal is over: the knife on the plate, its edge inwards */
  function poser() {
    const n = niv(), D = [500, 250], e = { phase: 'pose', k: [...D], cote: 1, tenu: false, b: [0, 0], boug: 0, faux: 0 };
    const sc = { nom: 'poser', e,
      bas(x, y) { if (e.phase === 'pose' && abs(x - e.k[0]) < 45 && abs(y - e.k[1] - 20) < 95) { e.tenu = true; e.b = [x - e.k[0], y - e.k[1]]; e.boug = 0; e.px = x; e.py = y; } },
      bouge(x, y) { if (!e.tenu) return; e.boug += hypot(x - e.px, y - e.py); e.px = x; e.py = y; if (e.boug > 10) e.k = [x - e.b[0], y - e.b[1]]; },
      haut() { if (!e.tenu) return; e.tenu = false; if (e.boug <= 10) { e.cote = -e.cote; h.cv.dataset.cote = e.cote; Son.bruit('pas'); return; } if (!dans(e.k[0], e.k[1], 300, 236, 130)) { e.k = [...D]; return; }
        if (e.cote > 0) { e.faux++; h.cv.dataset.faux = e.faux; e.k = [...D]; Son.bruit('non'); return ecrire('Les dents de la lame regardent vers le dehors, du côté du voisin. Touche le couteau pour le retourner.'); }
        e.phase = 'fin'; h.cv.dataset.phase = 'fin'; h.cv.dataset.fait = '1'; e.k = [332, 226]; Son.bruit('fete'); if (o.gagner) o.gagner('couverts-pose', n); ecrire('La lame regarde vers l’intérieur de l’assiette, pas vers un voisin. C’est l’usage à table.'); suite([['Recommencer', () => couper()], ['Continuer', () => o.retour(), true]]); },
      aide(p) { return e.phase !== 'pose' ? null : e.cote > 0 ? [D[0], D[1]] : [entre(D[0], 332, p), entre(D[1], 226, p)]; },
      dessin(g) { ovale(g, 300, 236, 150, 150, '#fffaf0', 3); ovale(g, 300, 236, 112, 112, 0, 1.5); fourchette(g, 276, 176, 0, 1); couteau(g, e.k[0], e.k[1], 0, 1, e.cote); } };
    const h = ouvert = toile('Le repas est fini', 'Pose ton couteau dans l’assiette, à côté de la fourchette. Les petites dents de la lame regardent vers l’intérieur : touche le couteau pour le retourner.', [['Plus tard', () => o.retour(), true]], sc); h.cv.dataset.phase = 'pose'; h.cv.dataset.cote = 1; h.D = D; return h;
  }
  const ouvrir = () => niv() < 1 ? choisir(0) : couper();
  return { ouvrir, choisir, couper, passer, poser, proposer: K => K === 'resto' ? [['Couteau et fourchette', ouvrir, true]] : [], get ouvert() { return ouvert; }, get M() { return M; } };
}
