// La lignée « Écrire » : la tablette d'argile, la plume et l'encre, les lettres mobiles, la machine à écrire, le texte en nombres. Même contrat que calculer.js.
import { THREE, M, piece, pave, toile, mot, plat } from './scene.js?v=13';
const PI = Math.PI, h = (a, b) => a + Math.floor(Math.random() * (b - a + 1)), un = l => l[h(0, l.length - 1)], cyl = (r, l, n = 32, r2) => new THREE.CylinderGeometry(r2 === undefined ? r : r2, r, l, n), tour = (p, n = 40) => new THREE.LatheGeometry(p.map(q => new THREE.Vector2(...q)), n), s1 = (n, m) => n + ' ' + m + (n > 1 ? 's' : ''), P = '"Baloo 2", system-ui';
const zone = (geo, g, x = 0, y = 0, z = 0) => { const m = new THREE.Mesh(geo, new THREE.MeshBasicMaterial({ transparent: true, opacity: 0, depthWrite: false })); m.position.set(x, y, z); m.userData.g = g; return m; };
const melange = l => { l = l.slice(); for (let i = l.length - 1; i > 0; i--) { const j = h(0, i); [l[i], l[j]] = [l[j], l[i]]; } return l; };
const aller = (S, m, x, y, z, ms, o) => { const a = m.position.clone(); return S.geste(ms, u => m.position.set(a.x + (x - a.x) * u, a.y + (y - a.y) * u, a.z + (z - a.z) * u), o); };
// les mots que l'enfant écrit lettre par lettre, et les touches de la machine : ils changent avec la langue, le reste se traduit dans joueurs/textes/. Ils gardent à peu près les mêmes longueurs ; ceux du texte en nombres n'ont besoin que des touches A E H I L N O P U.
const ECRITS = {
  fr: {
    plume: [[['LUNE', 'CHAT', 'PAPA'], ['SOLEIL', 'BATEAU', 'OISEAU'], ['ROI', 'AMI', 'MER']], [['PAPYRUS', 'SCRIBES'], ['LE CROCODILE', 'LE PHARAON VA'], ['LE NIL', 'LA MER']], [['BIBLIOTHÈQUE', 'HIÉROGLYPHE'], ['LE SCRIBE ÉCRIT', 'LA PLUME GLISSE'], ['LE LIVRE']]],
    presse: [[['lune', 'ami', 'nez', 'sol'], ['livre', 'encre', 'plume']], [['bol', 'dos', 'pie'], ['robe', 'pied', 'bague'], ['double', 'publie', 'bipède']]],
    touches: ['AZERTYUIOP', 'QSDFGHJKLM', 'WXCVBN'], machine: [['PAPA', 'LUNE', 'AMI'], ['MERCI', 'LAPIN', 'SOLEIL']], paires: [['MOI', 'TOI'], ['BON', 'JOUR'], ['JE LIS', 'UN LIVRE']], titres: [['TITRE', 'LIVRE'], ['LUNDI', 'NEZ']],
    fautes: [[['LINE', 'LUNE'], ['PULE', 'POULE'], ['LAPON', 'LAPIN']], [['PAPIILON', 'PAPILLON'], ['NUAAGE', 'NUAGE'], ['ELEPANT', 'ELEPHANT']]]
  },
  en: {
    plume: [[['MOON', 'DUCK', 'STAR'], ['FLOWER', 'RABBIT', 'CASTLE'], ['KING', 'SUN', 'SEA']], [['PAPYRUS', 'SCRIBES'], ['THE CROCODILE', 'THE PYRAMID'], ['THE NILE', 'THE SEA']], [['HIEROGLYPHS', 'CIVILISATION'], ['A SCRIBE WRITES', 'THE PEN GLIDES'], ['THE BOOK']]],
    presse: [[['moon', 'sun', 'nose', 'fish'], ['book', 'paper', 'press']], [['bed', 'dog', 'pig'], ['bread', 'bridge', 'pebble'], ['double', 'public', 'puddle']]],
    touches: ['QWERTYUIOP', 'ASDFGHJKL', 'ZXCVBNM'], machine: [['MOON', 'SUN', 'CAT'], ['THANKS', 'RABBIT', 'SUMMER']], paires: [['ME', 'YOU'], ['GOOD', 'DAY'], ['I READ', 'A BOOK']], titres: [['TITLE', 'STORY'], ['PARTY', 'BOX']],
    fautes: [[['LAON', 'LION'], ['PHNE', 'PHONE'], ['PIENO', 'PIANO']], [['APPPLE', 'APPLE'], ['PIIANO', 'PIANO'], ['ELEPANT', 'ELEPHANT']]]
  }
}, ecrits = () => ECRITS[window.Langues && Langues.active ? Langues.langue : 'fr'] || ECRITS.fr;
// un socle de bois commun à la lignée
const socle = (l, p) => piece(pave(l, .22, p, .25, .06), M.bois('#a06a3c', '#4a2812'), 0, -.22, 0);

// ================================================================ la tablette d'argile : une encoche vaut 1, un rond vaut 10
function argile(S) {
  const G = new THREE.Group(); G.add(socle(7, 4.6)); let marques = [];
  const terre = M.mat('#c08a5a', .9), dalle = piece(pave(4.1, .52, 3.2, .6, .2), terre, -.9, .04, 0, 'tablette'); G.add(dalle);
  // les signes sont peints en creux : ombre d'un côté, lumière de l'autre
  const creux = (x, a, b, l, k, incl) => { x.save(); x.translate(a, b); x.rotate(incl); const g = x.createLinearGradient(-l * .5, -k * .5, l * .6, k * .6); g.addColorStop(0, '#5f3a1e'); g.addColorStop(.55, '#8a5930'); g.addColorStop(1, '#d9a672'); x.fillStyle = 'rgba(240,200,150,.75)'; x.beginPath(); x.ellipse(4, 5, l, k, 0, 0, 7); x.fill(); x.fillStyle = g; x.beginPath(); x.ellipse(0, 0, l, k, 0, 0, 7); x.fill(); x.restore(); };
  const T = toile(1024, 800, (x, L, H) => {
    let g = 7; const r = () => (g = g * 16807 % 2147483647) / 2147483647; for (let i = 0; i < 260; i++) { x.fillStyle = r() < .5 ? 'rgba(90,52,24,.1)' : 'rgba(255,226,180,.12)'; x.beginPath(); x.arc(40 + r() * (L - 80), 40 + r() * (H - 80), 2 + r() * 7, 0, 7); x.fill(); }
    x.strokeStyle = 'rgba(95,56,28,.75)'; x.lineWidth = 7; x.beginPath(); x.moveTo(70, 235); x.lineTo(L - 70, 235); x.stroke();
    // le signe du mouton, à Uruk : un rond et une croix
    x.lineWidth = 15; x.strokeStyle = '#74471f'; x.beginPath(); x.arc(L / 2, 130, 66, 0, 7); x.moveTo(L / 2 - 66, 130); x.lineTo(L / 2 + 66, 130); x.moveTo(L / 2, 64); x.lineTo(L / 2, 196); x.stroke();
    const R = marques.filter(m => m === 10).length, C = marques.length - R; for (let i = 0; i < R; i++) creux(x, 120 + i % 9 * 98, 320 + Math.floor(i / 9) * 96, 42, 42, 0); const y0 = R ? 330 + Math.ceil(R / 9) * 96 : 340; for (let i = 0; i < C; i++) creux(x, 110 + i % 10 * 89, y0 + Math.floor(i / 10) * 130, 27, 54, .12);
  }); T.peindre(); G.add(plat(3.66, 2.86, T.mat, -.9, .565, 0, 'tablette'));
  // les deux calames : l'un penché, l'autre droit
  const roseau = M.bois('#d9b36a', '#8d6a2c'), faire = (g, x, bout) => { const c = new THREE.Group(); c.add(piece(cyl(.11, 2.2, 20), roseau, 0, 1.1, 0)); [.5, 1.15, 1.8].forEach(y => { const a = piece(new THREE.TorusGeometry(.112, .018, 8, 24), M.mat('#9c7634'), 0, y, 0); a.rotation.x = PI / 2; c.add(a); }); c.add(piece(cyl(.112, .1, 20), M.mat('#7d4c25', .9), 0, .05, 0)); c.add(zone(new THREE.BoxGeometry(.8, 2.4, .8), g, 0, 1.1, 0)); c.rotation.z = bout; c.position.set(x, .1, 0); c.traverse(m => { m.userData.g = g; }); c.userData.o = [x, .1, 0]; G.add(c); return c; }, A = faire('encoche', 1.95, .32), B = faire('rond', 2.95, 0);
  const val = () => marques.reduce((a, b) => a + b, 0), dernier = () => { marques.pop(); T.peindre(); o.change(1); S.demander(); };
  G.add(plat(.8, .34, mot('1', '#ffe9c2', 220), 1.95, .012, .75)); G.add(plat(.8, .34, mot('10', '#ffe9c2', 190), 2.95, .012, .75));
  const o = { groupe: G, valeur: val, nombre: () => marques.length, change() {},
    toucher(g) { if (g === 'tablette') { if (marques.length) { dernier(); o.change(0, 'Tu lisses l’argile avec le pouce : la dernière marque s’efface.'); } return; } const v = g === 'rond' ? 10 : 1; if (marques.filter(m => m === v).length >= (v === 10 ? 9 : 20)) return o.change(0, 'La ligne est pleine.'); const c = v === 10 ? B : A; S.geste(420, u => { const k = Math.sin(u * PI); c.position.set(c.userData.o[0] - k * (v === 10 ? 3.1 : 2.2), .1 + k * .55, k * .4); }, { cle: g }); marques.push(v); T.peindre(); o.change(1); },
    actions: () => marques.filter(m => m === 1).length >= 10 ? [['10 encoches → 1 rond', () => { let n = 10; marques = marques.filter(m => m !== 1 || n-- <= 0); marques.push(10); marques.sort((a, b) => b - a); T.peindre(); o.change(1); S.demander(); }]] : [], zero() { marques = []; T.peindre(); o.change(); S.demander(); } };
  return o;
}
argile.vue = [-.12, .98]; argile.montrer = o => { ['rond', 'rond', 'encoche', 'encoche', 'encoche', 'encoche'].forEach(g => o.toucher(g)); };
argile.aide = t => t < 1 ? 'Le roseau penché fait une encoche : elle vaut 1.' : 'Le roseau penché fait une encoche : 1. Le roseau droit fait un rond : 10.';
argile.defis = t => {
  const v = (n, peu) => o => o.valeur() !== n ? 'Tu as marqué ' + o.valeur() + '. Il faut ' + n + '. Touche l’argile pour effacer la dernière marque.' : !peu || o.nombre() === Math.floor(n / 10) + n % 10 || 'C’est juste, mais dix encoches s’échangent contre un rond.';
  if (t < 1) { const a = h(2, 5), b = h(1, 3); return [{ dire: 'Tu es scribe. Ce rond avec une croix veut dire « mouton ». Écris ' + a + ' moutons.', but: v(a) }, { dire: s1(b, 'mouton') + (b > 1 ? ' naissent' : ' naît') + '. Ajoute ' + (b > 1 ? 'leurs encoches.' : 'son encoche.'), but: v(a + b), garde: 1 }, { dire: 'Écris 10 avec une seule marque. Prends le roseau droit !', but: v(10, 1) }]; }
  const a = h(1, Math.min(6, t + 1)) * 10 + h(2, 6), b = 10 - a % 10 + h(1, 3), c = h(1, 2) * 10;
  return [{ dire: 'Écris ' + a + ' moutons, avec le moins de marques possible.', but: v(a, 1) }, { dire: 'Le berger en ajoute ' + b + '. Écris-les, puis range tes dix encoches en un rond.', but: v(a + b, 1), garde: 1 }, { dire: 'Une autre tablette : ' + (c + 5) + ' moutons le matin, et ' + c + ' de plus le soir. Écris le total.', but: v(2 * c + 5, 1) }];
};

// ================================================================ la plume et l'encre : elle ne porte que quelques lettres à la fois
function plume(S, t) {
  const G = new THREE.Group(); G.add(socle(7.4, 5)); const CAP = t < 1 ? 3 : t < 3 ? 4 : 5; let texte = 'LUNE', ecrit = [], encre = 0, coul = 'noir', bains = 0;
  const C = { noir: '#231d2b', rouge: '#b3261e' };
  // la feuille de papyrus : des bandes croisées, les bords un peu relevés
  const pg = new THREE.PlaneGeometry(4.6, 3.3, 40, 24), q = pg.attributes.position; for (let i = 0; i < q.count; i++) { const x = q.getX(i), y = q.getY(i); q.setZ(i, Math.max(0, Math.abs(x) - 1.9) ** 2 * .9 + .012 * Math.sin(x * 5 + y * 3)); } pg.computeVertexNormals();
  const T = toile(1280, 918, (x, L, H) => { x.fillStyle = '#ecd6a2'; x.fillRect(0, 0, L, H); let g = 5; const r = () => (g = g * 16807 % 2147483647) / 2147483647; for (let i = 0; i < 80; i++) { x.fillStyle = r() < .5 ? 'rgba(160,115,50,.13)' : 'rgba(255,248,215,.22)'; x.fillRect(0, r() * H, L, 3 + r() * 12); x.fillRect(r() * L, 0, 2 + r() * 8, H); }
    const l = texte.split(''), par = 7, pas = Math.min(170, 1130 / Math.min(par, l.length)), y0 = l.length > par ? 340 : 480; x.textAlign = 'center'; x.textBaseline = 'middle';
    l.forEach((c, i) => { const a = 90 + pas / 2 + i % par * pas + (l.length <= par ? (1100 - pas * l.length) / 2 : 0), b = y0 + Math.floor(i / par) * 260, e = ecrit[i]; if (c === ' ') return; x.font = '700 italic 190px Georgia, "Times New Roman", serif'; if (!e) { x.fillStyle = 'rgba(120,85,40,.24)'; x.fillText(c, a, b); return; } x.globalAlpha = e[1]; x.fillStyle = C[e[0]]; x.fillText(c, a, b); x.globalAlpha = 1; });
  }); T.peindre(); T.mat.side = THREE.DoubleSide; const f = piece(pg, T.mat, -.95, .03, .15, 'feuille'); f.rotation.x = -PI / 2; G.add(f);
  // deux encriers : le noir pour le texte, le rouge pour les titres
  const pot = (g, x, z, c) => { const p = new THREE.Group(); p.add(piece(tour([[0, 0], [.46, 0], [.55, .12], [.52, .42], [.4, .54], [.4, .62], [.33, .62], [.33, .5], [0, .5]]), M.mat(g === 'noir' ? '#3d6f8c' : '#d08a3c', .35))); const e = piece(cyl(.33, .02), new THREE.MeshStandardMaterial({ color: c, roughness: .12 }), 0, .52, 0); p.add(e); p.position.set(x, 0, z); p.traverse(m => { m.userData.g = g; }); G.add(p); }; pot('noir', 2.55, -.6, C.noir); pot('rouge', 2.55, .85, C.rouge);
  // le roseau taillé, sa réserve d'encre et la goutte au bout
  const R = new THREE.Group(), pointe = piece(cyl(.012, .5, 16, .085), M.mat('#7a5320', .6), 0, .25, 0); R.add(piece(cyl(.085, 2.2, 18), M.bois('#e0ba6b', '#94702f'), 0, 1.6, 0)); R.add(pointe); const goutte = piece(cyl(.02, .3, 14, .07), new THREE.MeshStandardMaterial({ color: C.noir, roughness: .2 }), 0, .17, 0); goutte.scale.set(1.25, 1, 1.25); goutte.visible = false; R.add(goutte); R.rotation.set(-.35, 0, -.6); const REPOS = [2.35, .15, -2]; R.position.set(...REPOS); R.traverse(m => { m.raycast = () => {}; }); G.add(R);
  const peindre = () => { T.peindre(); S.demander(); }, prochain = () => { let i = ecrit.length; while (texte[i] === ' ') i++; return i; }, fini = () => ecrit.filter(Boolean).length === texte.replace(/ /g, '').length;
  const o = { groupe: G, valeur: () => ecrit.filter(Boolean).length, bains: () => bains, fini, encre: () => encre, cap: CAP, couleurs: () => [...new Set(ecrit.filter(Boolean).map(e => e[0]))].join(), change() {}, texte(m) { texte = m; o.zero(); },
    toucher(g) { if (g === 'feuille') { if (fini()) return o.change(0, 'Le mot est fini.'); if (!encre) { S.geste(260, u => { R.rotation.z = -.6 + Math.sin(u * PI * 4) * .05; }); return o.change(0, 'La plume gratte : plus d’encre ! Trempe-la dans un encrier.'); }
        const i = prochain(), pas = 4.1 / Math.min(7, texte.length); ecrit[i] = [coul, .55 + .45 * encre / CAP]; encre--; goutte.scale.y = Math.max(.15, encre / CAP); goutte.visible = encre > 0; aller(S, R, -2.75 + pas * (i % 7 + .5), .1, texte.length > 7 ? -.1 + Math.floor(i / 7) * .9 : .35, 220, { cle: 'r' }); peindre(); o.change(1); return; }
      coul = g; bains++; encre = CAP; goutte.material.color.set(C[g]); goutte.visible = true; goutte.scale.y = 1; const z = g === 'noir' ? -.6 : .85; aller(S, R, 2.55, .9, z, 200, { cle: 'r' }).then(() => S.geste(300, u => { R.position.y = .9 - Math.sin(u * PI) * .5; }, { cle: 'r' })); o.change(1); },
    zero() { ecrit = []; encre = bains = 0; goutte.visible = false; aller(S, R, ...REPOS, 200, { cle: 'r' }); peindre(); o.change(); } };
  return o;
}
plume.vue = [-.1, .98]; plume.montrer = o => { o.texte('SOLEIL'); ['rouge', 'feuille', 'noir', 'feuille', 'feuille'].forEach(g => o.toucher(g)); o.toucher('feuille'); };
plume.aide = t => 'Trempe la plume dans l’encrier, puis touche la feuille : elle écrit une lettre. Elle porte de l’encre pour ' + (t < 1 ? 3 : t < 3 ? 4 : 5) + ' lettres.';
plume.defis = t => {
  const cap = t < 1 ? 3 : t < 3 ? 4 : 5, ecris = (dire, m, c, min) => ({ dire, debut: o => o.texte(m), but: o => !o.fini() ? 'Il manque des lettres. Touche la feuille.' : o.couleurs() !== c ? 'Ce n’est pas la bonne encre. Recommence avec la flèche ronde.' : !min || o.bains() <= Math.ceil(m.replace(/ /g, '').length / cap) || 'Tu as trempé ' + o.bains() + ' fois. On peut faire moins : finis toute l’encre avant de retremper.' });
  const [a, b, c] = ecrits().plume[t < 1 ? 0 : t < 3 ? 1 : 2].map(un), n = b.replace(/ /g, '').length;
  return [ecris('Écris « ' + a + ' » à l’encre noire.', a, 'noir'), ecris('« ' + b + ' » a ' + n + ' lettres, et la plume en porte ' + cap + '. Écris-le en trempant le moins possible.', b, 'noir', 1), ecris('En Égypte, le rouge servait pour les titres. Écris le titre « ' + c + ' » en rouge.', c, 'rouge')];
};

// ================================================================ les lettres mobiles : on compose à l'envers, et l'on imprime autant que l'on veut
function presse(S, t) {
  const G = new THREE.Group(); G.add(socle(7.6, 5.6)); const plomb = M.mat('#8d95a3', .45), CASES = 8; plomb.metalness = .35; let mots = 'lune', casse = [], ligne = [], encre = 0, tirages = 0, objets = [], bas = 0;
  // le plateau où l'on aligne les lettres, sous la presse
  G.add(piece(pave(4.4, .16, 1.3, .08, .03), M.bois('#7b4a26', '#331a09'), 0, 0, -1.15)); const fond = piece(pave(4, .05, 1, .05, .02), M.mat('#3a3330', .6), 0, .15, -1.15); G.add(fond);
  [-1, 1].forEach(s => { G.add(piece(pave(.34, 3, .5, .06, .03), M.bois('#9a5f30', '#43210d'), s * 2.55, 0, -1.15)); }); G.add(piece(pave(5.6, .45, .62, .1, .04), M.bois('#9a5f30', '#43210d'), 0, 2.95, -1.15));
  // la vis de bois, son bras et la platine qui descend
  const V = new THREE.Group(), pas = []; for (let i = 0; i <= 120; i++) { const a = i / 120 * PI * 10; pas.push(new THREE.Vector3(Math.cos(a) * .2, .3 + i / 120 * 1.1, Math.sin(a) * .2)); } V.add(piece(cyl(.19, 1.5, 24), M.bois('#b87a42', '#5b2f12'), 0, .75, 0)); V.add(piece(new THREE.TubeGeometry(new THREE.CatmullRomCurve3(pas), 160, .045, 8), M.bois('#d19a5e', '#7d4a20'))); const bras = piece(cyl(.075, 2.6, 16), M.bois('#d9a765', '#84511f'), .1, .22, .9); bras.rotation.set(PI / 2, 0, .1); V.add(bras); V.add(piece(new THREE.SphereGeometry(.15, 20, 14), M.laiton(), -.03, .22, 2.2)); V.position.set(0, 1.62, -1.15); G.add(V);
  const PL = piece(pave(4, .2, 1.1, .06, .03), M.bois('#8a5328', '#3a1c0a'), 0, 1.44, -1.15); G.add(PL); [V, PL].forEach(x => x.traverse(m => { m.userData.g = 'presse'; }));
  // les tampons d'encre
  const balle = piece(new THREE.SphereGeometry(.42, 28, 18, 0, 7, 0, PI / 2), M.mat('#2a2230', .5), -3.15, .5, -1.2, 'encre'); balle.rotation.x = PI; G.add(balle); G.add(piece(cyl(.1, .55, 16), M.bois('#c98b4b', '#6b3b16'), -3.15, .76, -1.2, 'encre'));
  G.add(zone(new THREE.BoxGeometry(.95, 1.1, 1.1), 'encre', -3.15, .5, -1.15));
  // la feuille imprimée
  const F = toile(1024, 480, (x, L, H) => { x.fillStyle = '#fff9e8'; x.fillRect(0, 0, L, H); x.strokeStyle = '#d9c9a2'; x.lineWidth = 6; x.strokeRect(22, 22, L - 44, H - 44); if (!tirages) { x.fillStyle = '#c9b88e'; x.font = '700 62px ' + P; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText('la feuille', L / 2, H / 2); return; } x.fillStyle = '#1f1a26'; x.font = '800 250px ' + P; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(imprime, L / 2, H / 2 + 20, L - 120); }); let imprime = ''; F.peindre(); const papiers = []; for (let i = 0; i < 7; i++) { const m = piece(pave(2.5, .035, 1.17, .02, .006), M.mat('#fff4d8', .9), 1.45 + (i % 2) * .03, .01 + i * .045, .35 + (i % 3) * .015); m.visible = i < 1; papiers.push(m); G.add(m); } const page = plat(2.44, 1.14, F.mat, 1.45, .06, .35); G.add(page); const compte = toile(256, 256, (x, L, H, n) => { x.fillStyle = '#ffe9b8'; x.font = '800 150px ' + P; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText('× ' + n, L / 2, H / 2 + 10); }); compte.peindre(0); G.add(plat(.75, .75, compte.mat, 3.1, .01, .4));
  // un caractère de métal : la lettre y est à l'envers, comme dans un miroir
  const cube = new THREE.BoxGeometry(.4, .42, .56), dessin = c => { const u = toile(200, 280, (x, L, H, e) => { x.fillStyle = e ? '#33303d' : '#c4cad4'; x.fillRect(0, 0, L, H); x.strokeStyle = e ? '#1c1a24' : '#8b93a1'; x.lineWidth = 10; x.strokeRect(5, 5, L - 10, H - 10); x.save(); x.translate(L / 2, H / 2 + 4); x.scale(-1, 1); x.fillStyle = e ? '#0c0a12' : '#20242e'; x.font = '800 220px ' + P; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(c, 0, 0); x.restore(); }); u.peindre(0); return u; };
  function garnir() { objets.forEach(b => G.remove(b)); objets = casse.map((c, i) => { const b = new THREE.Group(); b.add(piece(cube, plomb, 0, .21, 0)); const u = dessin(c); b.add(plat(.4, .56, u.mat, 0, .424, 0)); b.userData = { g: 'l' + i, c, u, x: -2.85 + i % 4 * .66, z: .35 + Math.floor(i / 4) * .82, mis: 0 }; b.traverse(m => { m.userData.g = 'l' + i; }); b.position.set(b.userData.x, .12, b.userData.z); G.add(b); return b; }); }
  G.add(piece(pave(2.86, .1, 2.6, .08, .03), M.bois('#6e4122', '#2d1507'), -1.86, 0, 1.2)); 
  const range = () => ligne.forEach((b, i) => aller(S, b, (ligne.length - 1) / 2 * .43 - i * .43, .2, -1.15, 240, { cle: b.userData.g }));   // la première lettre est à droite : le papier retourne tout
  const lu = () => ligne.map(b => b.userData.c).join(''), sec = () => { encre = 0; objets.forEach(b => b.userData.u.peindre(0)); };
  const o = { groupe: G, valeur: () => tirages, compose: lu, imprime: () => tirages ? imprime : '', encre: () => encre, casse: () => casse, change() {},
    pose(m, l) { mots = m; casse = l; o.zero(); garnir(); S.demander(); },
    toucher(g) { if (/^l\d/.test(g)) { const b = objets[+g.slice(1)]; if (bas) return; if (tirages) { tirages = 0; imprime = ''; F.peindre(); compte.peindre(0); } if (b.userData.mis) { ligne.splice(ligne.indexOf(b), 1); b.userData.mis = 0; aller(S, b, b.userData.x, .12, b.userData.z, 240, { cle: g }); } else { if (ligne.length >= CASES) return; ligne.push(b); b.userData.mis = 1; } if (encre) sec(); range(); o.change(1); return; }
      if (g === 'encre') { if (!ligne.length) return o.change(0, 'Pose d’abord des lettres : touche-les dans la caisse.'); encre = 1; const y = balle.position.clone(); ligne.forEach(b => b.userData.u.peindre(1)); S.geste(600, u => { const k = Math.sin(u * PI); balle.position.set(y.x + k * 2.6, y.y + k * .5, y.z); if (u === 1) balle.position.set(-3.15, .5, -1.2); }, { cle: 'balle' }); o.change(1); return; }
      if (!ligne.length) return o.change(0, 'Il n’y a pas encore de lettres sous la presse.'); if (!encre) return o.change(0, 'Il faut de l’encre : touche le tampon noir.'); if (bas) return; bas = 1; tirages++; imprime = lu(); const n = tirages; S.geste(620, u => { const k = Math.sin(u * PI); V.rotation.y = -k * 1.3; V.position.y = 1.62 - k * .72; PL.position.y = 1.44 - k * .72; }).then(() => { bas = 0; F.peindre(); compte.peindre(n); papiers.forEach((m, i) => { m.visible = i < Math.min(7, n + 1); }); page.position.y = .055 + (Math.min(7, n + 1) - 1) * .045; S.demander(); o.change(1); }); },
    zero() { ligne.forEach(b => { b.userData.mis = 0; aller(S, b, b.userData.x, .12, b.userData.z, 200, { cle: b.userData.g }); }); ligne = []; sec(); tirages = 0; imprime = ''; F.peindre(); compte.peindre(0); papiers.forEach((m, i) => { m.visible = !i; }); page.position.y = .06; o.change(); S.demander(); } };
  o.pose('lune', ['n', 'l', 'u', 'e', 'o', 'a']); return o;
}
presse.vue = [-.28, .74]; presse.montrer = o => { o.pose('lune', ['n', 'l', 'u', 'e', 'o', 'a']); ['l1', 'l2', 'l0', 'l3', 'encre', 'presse'].forEach(g => o.toucher(g)); };
presse.aide = () => 'Touche les lettres dans l’ordre du mot, puis le tampon noir, puis la presse. Les lettres sont à l’envers, comme dans un miroir !';
presse.defis = t => {
  const caisse = (m, plus) => melange(m.split('').concat(plus.filter(c => !m.includes(c))).slice(0, 8)), imp = (dire, m, plus, n = 1, garde) => ({ dire, garde, ...(garde ? {} : { debut: o => o.pose(m, caisse(m, plus)) }), but: o => !o.valeur() ? 'Pose les lettres, mets de l’encre, puis touche la presse.' : o.imprime() !== m ? 'Tu as imprimé « ' + o.imprime() + ' ». Il fallait « ' + m + ' ». Remets une lettre dans la caisse en la touchant.' : o.valeur() < n ? 'Tu as ' + s1(o.valeur(), 'feuille') + '. Continue à presser.' : o.valeur() === n || n < 2 || 'Il y a trop de feuilles : ' + o.valeur() + '. Recommence avec la flèche ronde.' });
  const a = un(ecrits().presse[0][t < 1 ? 0 : 1]), b = un(ecrits().presse[1][t < 1 ? 0 : t < 3 ? 1 : 2]), k = t < 1 ? 0 : t < 3 ? h(3, 5) : h(3, 4), p = t < 1 ? 0 : t < 3 ? 2 : 4;
  return [imp('Compose et imprime le mot « ' + a + ' ».', a, ['o', 'r', 't']), imp('Attention au miroir ! Imprime « ' + b + ' », sans confondre b, d, p et q.', b, ['b', 'd', 'p', 'q']), t < 1 ? imp('Le mot est prêt : plus besoin de le recopier. Imprime 3 feuilles en tout.', b, [], 3, 1) : imp('Chaque feuille servira pour ' + p + ' pages. Il faut ' + k * p + ' pages. Continue jusqu’au bon nombre de feuilles.', b, [], k, 1)];
};

// ================================================================ la machine à écrire : une touche, une lettre
function machine(S, t) {
  const G = new THREE.Group(); G.add(socle(6.5, 5.2)); const noir = new THREE.MeshStandardMaterial({ color: '#20242e', roughness: .25, metalness: .3 }), acier = M.acier(), PLACES = 9; let lignes = [''], vise = '';
  // le corps, plus haut au fond
  G.add(piece(pave(5.7, .5, 4.3, .4, .1), noir, 0, 0, .2)); G.add(piece(pave(5.1, 1.35, 1.6, .3, .12), noir, 0, .45, -1.1)); [-1, 1].forEach(s => { const d = piece(cyl(.52, .16, 36), noir, s * 1.6, 1.86, -.95); G.add(d); const e = piece(cyl(.2, .2, 24), acier, s * 1.6, 1.87, -.95); G.add(e); });
  const panier = piece(new THREE.TorusGeometry(.72, .13, 14, 40, PI), M.mat('#3a4050', .4), 0, 1.8, -.72); panier.rotation.x = -PI / 2 + .1; panier.rotation.z = PI; G.add(panier); for (let i = 0; i < 13; i++) { const a = PI + i / 12 * PI, b = piece(new THREE.BoxGeometry(.03, .03, .62), acier, Math.cos(a) * .36, 1.83, -.72 - Math.sin(a) * .34); b.rotation.y = PI / 2 - a; G.add(b); }
  // le chariot : le rouleau, la feuille, le levier et la sonnette
  const K = new THREE.Group(); K.position.set(0, 2.25, -1.45); G.add(K); const rl = piece(cyl(.3, 4.6, 36), M.mat('#3b3f49', .7)); rl.rotation.z = PI / 2; K.add(rl); [-1, 1].forEach(s => { const m = piece(cyl(.24, .26, 28), noir, s * 2.44, 0, 0); m.rotation.z = PI / 2; K.add(m); }); const lev = piece(cyl(.05, 1, 14), acier, -2.5, .3, .42, 'levier'); lev.rotation.set(.9, 0, .15); K.add(lev); const bout = piece(new THREE.SphereGeometry(.17, 20, 14), M.mat('#d8433f', .35), -2.58, .62, .82, 'levier'); K.add(bout); K.add(zone(new THREE.BoxGeometry(.75, 1.1, 1.1), 'levier', -2.52, .45, .6));
  const F = toile(1080, 690, (x, L, H) => { x.fillStyle = '#fffaf0'; x.fillRect(0, 0, L, H); x.textAlign = 'center'; x.textBaseline = 'middle'; const n = lignes.length, w = 104; for (let k = 0; k < n; k++) { const y = H - 130 - (n - 1 - k) * 190; if (k === n - 1) for (let i = 0; i < PLACES; i++) { x.fillStyle = i === lignes[k].length ? '#f6b93b' : '#dcd3bd'; x.fillRect(72 + i * w + 12, y + 76, w - 24, 8); } x.fillStyle = '#23202c'; x.font = '700 128px "Courier New", monospace'; [...lignes[k]].forEach((c, i) => x.fillText(c, 72 + (i + .5) * w, y)); } }); F.peindre(); const fe = piece(new THREE.PlaneGeometry(3.6, 2.3), F.mat, 0, 1.38, .12, 'feuille'); fe.rotation.x = -.16; F.mat.side = THREE.DoubleSide; K.add(fe);
  const cloche = piece(new THREE.SphereGeometry(.22, 24, 14, 0, 7, 0, PI / 2), M.laiton(), 2.35, 1.82, -.6); G.add(cloche);
  // les touches rondes, cerclées de métal
  const R = ecrits().touches, touches = {}, rond = cyl(.215, .1, 28), jonc = new THREE.TorusGeometry(.215, .03, 8, 32), tige = cyl(.03, .5, 8), blanc = M.mat('#fbf6e6', .4), or = M.mat('#ffd45c', .4);
  R.forEach((l, r) => [...l].forEach((c, i) => { const q = new THREE.Group(); q.userData.g = c; q.position.set((i - 4.5) * .53 + r * .1 + (r === 2 ? .55 : 0), .98 - r * .16, .42 + r * .6); const b = piece(rond, blanc); q.add(b); const j = piece(jonc, acier, 0, .05, 0); j.rotation.x = PI / 2; q.add(j); q.add(piece(tige, acier, 0, -.28, 0)); q.add(plat(.36, .36, mot(c, '#1d2340', 200), 0, .054, 0)); q.add(zone(new THREE.BoxGeometry(.52, .2, .58), c, 0, .02, 0)); q.userData.b = b; q.userData.y = q.position.y; touches[c] = q; G.add(q); }));
  const esp = new THREE.Group(); esp.userData.g = ' '; esp.position.set(0, .5, 2.24); esp.add(piece(pave(3, .13, .36, .16, .04), M.mat('#e9dfc4', .4))); esp.userData.y = .5; touches[' '] = esp; G.add(esp);
  const der = () => lignes[lignes.length - 1], glisse = () => { const x = (4 - Math.min(PLACES, der().length)) * .2, a = K.position.x; S.geste(150, u => { K.position.x = a + (x - a) * u; }, { cle: 'k' }); }, montre = () => { const s = vise && t < 1 ? vise[lignes.join('|').length] : ''; Object.keys(touches).forEach(c => { if (touches[c].userData.b) touches[c].userData.b.material = c === s ? or : blanc; }); F.peindre(); glisse(); S.demander(); };
  const o = { groupe: G, valeur: () => lignes.join('|'), change() {}, modele(m) { vise = m; montre(); },
    toucher(c) { if (c === 'feuille') return; if (c === 'levier') { if (lignes.length > 2) return o.change(0, 'La feuille est pleine. Prends-en une autre avec la flèche ronde.'); S.geste(260, u => { lev.rotation.z = .15 - Math.sin(u * PI) * .5; }); lignes.push(''); montre(); o.change(1); return; }
      if (!touches[c]) return; if (der().length >= PLACES) return o.change(0, 'Ding ! La ligne est pleine. Pousse le levier rouge.'); const q = touches[c]; S.geste(170, u => { q.position.y = q.userData.y - Math.sin(u * PI) * .12; }, { cle: 't' + c }); lignes[lignes.length - 1] += c; montre(); o.change(1); if (der().length === PLACES) o.change(0, 'Ding ! C’est le bout de la ligne.'); },
    zero() { lignes = ['']; montre(); o.change(); } };
  montre(); return o;
}
machine.vue = [-.16, .62]; machine.montrer = o => { [...'BONJOUR'].forEach(c => o.toucher(c)); };
machine.aide = () => 'Touche les lettres. Le levier rouge fait passer à la ligne. On ne peut pas effacer : si tu te trompes, prends une autre feuille avec la flèche ronde.';
machine.defis = t => {
  const f = (dire, m, conseil) => ({ dire, debut: o => o.modele(m), but: o => o.valeur() === m ? true : !o.valeur() ? 'La feuille est encore blanche.' : m.startsWith(o.valeur()) ? conseil || 'C’est bien parti. Continue !' : 'Ce n’est pas tout à fait cela. On ne peut pas effacer : prends une autre feuille avec la flèche ronde.' }), a = un(ecrits().machine[t < 1 ? 0 : 1]), [[moi, toi], [bon, jour], [lis, livre]] = ecrits().paires;
  if (t < 1) return [f('Écris « ' + a + ' ». La bonne touche s’allume.', a), f('Écris « ' + moi + ' », un espace avec la barre du bas, puis « ' + toi + ' ».', moi + ' ' + toi), f('Écris « ' + bon + ' », passe à la ligne avec le levier rouge, puis « ' + jour + ' ».', bon + '|' + jour, 'Pousse le levier rouge pour passer à la ligne.')];
  const c = un(ecrits().titres[t < 3 ? 0 : 1]), e = (9 - c.length) / 2;
  return [f('Écris « ' + a + ' ».', a), f('Écris « ' + lis + ' », passe à la ligne, puis « ' + livre + ' ».', lis + '|' + livre, 'Continue. Le levier rouge fait passer à la ligne.'), f('Une ligne a 9 places, et « ' + c + ' » en prend ' + c.length + '. Écris-le juste au milieu, comme un titre.', ' '.repeat(e) + c, 'Il faut autant d’espaces à gauche qu’à droite. Compte les places libres, puis partage en deux.')];
};

// ================================================================ le texte en nombres : on corrige, on copie, et chaque lettre a son numéro
function texte(S, t) {
  const G = new THREE.Group(); G.add(socle(7.4, 5.4)); const gris = M.mat('#cdd3df', .35), sombre = M.mat('#2a3042', .4); gris.metalness = .3; let s = '', cur = 0, copie = '', pas = 0;
  G.add(piece(pave(6, .2, 3.1, .25, .06), gris, 0, 0, 1)); const E = new THREE.Group(); E.position.set(0, .16, -.55); E.rotation.x = -.2; G.add(E); const dos = piece(pave(6, .16, 3.7, .25, .05), gris); dos.rotation.x = PI / 2; dos.position.set(0, 1.85, -.08); E.add(dos);
  const T = toile(1200, 720, (x, L, H) => { const g = x.createLinearGradient(0, 0, 0, H); g.addColorStop(0, '#1c2c52'); g.addColorStop(1, '#14203e'); x.fillStyle = g; x.fillRect(0, 0, L, H); x.fillStyle = '#fffdf6'; x.beginPath(); x.roundRect(50, 60, L - 100, 380, 28); x.fill();
    const l = [...s], w = Math.min(120, 1020 / Math.max(1, l.length)), x0 = L / 2 - w * l.length / 2; x.textAlign = 'center'; x.textBaseline = 'middle';
    l.forEach((c, i) => { x.fillStyle = '#1d2340'; x.font = '800 ' + Math.min(150, w * 1.35) + 'px ' + P; x.fillText(c, x0 + (i + .5) * w, 215); if (w > 62) { x.fillStyle = '#2c7f77'; x.font = '700 ' + Math.min(48, w * .5) + 'px ' + P; x.fillText(c.charCodeAt(0), x0 + (i + .5) * w, 375); } }); x.fillStyle = '#e2543b'; x.fillRect(x0 + cur * w - 5, 118, 10, 190);
    x.fillStyle = '#9fb4dc'; x.font = '700 54px ' + P; x.fillText(copie ? 'copié : ' + (copie.length > 12 ? copie.length + ' lettres' : copie) : 'dans la machine, chaque lettre est un nombre', L / 2, 550, L - 120); x.fillText(s1(l.length, 'lettre'), L / 2, 635); }, true);
  const ec = plat(5.7, 3.42, T.mat, 0, 1.87, .1); ec.rotation.x = 0; E.add(ec);
  const touches = {}, touche = (g, m, x, z, l, c, clair) => { const q = new THREE.Group(); q.position.set(x, .2, z); q.add(piece(pave(l, .14, .58, .1, .04), M.mat(c, .4))); const u = toile(Math.round(240 * l / .58), 240, (y, L, H) => { y.fillStyle = clair ? '#fff' : '#1d2340'; y.font = '800 ' + (m.length > 1 ? 110 : 170) + 'px ' + P; y.textAlign = 'center'; y.textBaseline = 'middle'; y.fillText(m, L / 2, H / 2 + 10, L - 24); }); u.peindre(); q.add(plat(l * .94, .54, u.mat, 0, .146, 0)); q.traverse(n => { n.userData.g = g; }); touches[g] = q; G.add(q); };
  G.add(piece(pave(5.7, .03, 2.2, .15, .01), sombre, 0, .19, 1.35)); const L1 = ['A', 'E', 'H', 'I', 'L', 'N', 'O', 'P', 'U']; L1.forEach((c, i) => touche(c, c, (i - 4) * .62, .66, .55, '#fbf6e6')); touche('g', '◀', -2.26, 1.36, .9, '#8fd3ff'); touche('d', '▶', -1.28, 1.36, .9, '#8fd3ff'); touche('x', 'Effacer', .62, 1.36, 2.4, '#e2543b', true); touche('c', 'Tout copier', -1.32, 2.06, 2.7, '#ffd45c'); touche('v', 'Coller', 1.5, 2.06, 2.4, '#9be58a');
  const montre = () => { T.peindre(); S.demander(); }, o = { groupe: G, valeur: () => s, curseur: () => cur, pas: () => pas, change() {}, depart(m, k) { s = m; cur = k === undefined ? m.length : k; copie = ''; pas = 0; o.init = [m, cur]; montre(); },
    toucher(g) { const q = touches[g]; if (!q) return; S.geste(150, u => { q.position.y = .2 - Math.sin(u * PI) * .08; }, { cle: 't' + g }); if (g === 'g') cur = Math.max(0, cur - 1); else if (g === 'd') cur = Math.min(s.length, cur + 1); else if (g === 'c') { copie = s; pas++; } else { const a = g === 'x' ? '' : g === 'v' ? copie : g; if (g === 'v' && !copie) return o.change(0, 'Il n’y a rien à coller. Touche d’abord « Tout copier ».'); if (s.length + a.length > 64) return o.change(0, 'C’est déjà très long !'); if (g === 'x') { if (!cur) return o.change(0, 'Effacer enlève la lettre à gauche du trait rouge.'); s = s.slice(0, cur - 1) + s.slice(cur); cur--; } else { s = s.slice(0, cur) + a + s.slice(cur); cur += a.length; } pas++; } montre(); o.change(1); },
    zero() { o.depart(...(o.init || ['', 0])); o.change(); } };
  o.depart('LINE'); return o;
}
texte.vue = [-.12, .5]; texte.montrer = o => o.depart('PLUME', 3);
texte.aide = () => 'Les flèches bleues déplacent le trait rouge. « Effacer » enlève la lettre juste à gauche du trait.';
texte.defis = t => {
  const f = (dire, d, m, conseil, max) => ({ dire, debut: o => o.depart(d), but: o => o.valeur() !== m ? (o.valeur().length > m.length && m.length > 6 ? 'C’est trop long. Recommence avec la flèche ronde.' : conseil) : !max || o.pas() <= max || 'C’est juste ! Mais on peut aller plus vite : copie tout, colle, puis recopie tout. Essaie en ' + max + ' touches au plus.' }), [a, b] = un(ecrits().fautes[t < 1 ? 0 : 1]), n = t < 1 ? 4 : t < 3 ? 8 : 16, k = Math.log2(n);
  const c = h(3, t < 1 ? 5 : 12), L = String.fromCharCode(64 + c), q = [2, 1, -1].map(i => String.fromCharCode(64 + c + i)).filter(x => x !== L);
  return [f('Il y a une faute dans « ' + a + ' ». Corrige-la pour écrire « ' + b + ' ».', a, b, 'Place le trait rouge juste après la faute, efface, puis touche la bonne lettre.'), f('Écris « HA » ' + n + ' fois de suite, pour bien rire. Sers-toi de « Tout copier » et « Coller ».', 'HA', 'HA'.repeat(n), 'Copie tout, puis colle. Chaque fois, le rire devient deux fois plus long.', t < 1 ? 0 : 2 * k),
    t < 3 ? { q: ['Dans la machine, A porte le numéro 65, B le numéro 66. Quelle lettre porte le ' + (64 + c) + ' ?', L, q[0], q[1], 'Avance dans l’alphabet en comptant : A 65, B 66, C 67…'], debut: o => o.depart('AB') } : { q: ['A porte le numéro 65. En ajoutant 32, on obtient la petite lettre. Quel est le numéro de c ?', '99', '67', '97', 'C porte le 67. 67 + 32 = 99.'], debut: o => o.depart('ABC') }];
};
export default { argile, plume, presse, machine, texte };
