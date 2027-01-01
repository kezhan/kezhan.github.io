/* The page of the village: it opens the 3D view (monde.js) or, without WebGL, the drawn one (carte.js), and holds the doors, the map, the words and the story. */
const $ = id => document.getElementById(id), P = window.VILLAGE, PORTES = window.PORTES, H = window.Histoire, Son = window.Son, J = window.Joueurs, C = window.Chemin, { hypot, max, min, abs } = Math;
const calme = matchMedia('(prefers-reduced-motion: reduce)').matches, q = new URLSearchParams(location.search); if (q.has('vite')) window.VITE = +q.get('vite') || 1;
let joueur = null, age = 6; try { joueur = J && J.actif(); const d = J && J.difficulte && J.difficulte('ile-des-jeux'); age = d || (joueur ? +joueur.age : 6); } catch (e) { /* no player */ }
const memoire = { lire: k => { try { return JSON.parse(sessionStorage.getItem('village-' + k)); } catch (e) { return null; } }, ecrire: (k, v) => { try { v ? sessionStorage.setItem('village-' + k, JSON.stringify(v)) : sessionStorage.removeItem('village-' + k); } catch (e) { /* private window */ } } };
const lieux = P.batiments.filter(b => b.nom).concat(P.lieux), nomDe = id => (lieux.find(l => l.id === id) || {}).nom;
const el = (t, c, h) => { const e = document.createElement(t); if (c) e.className = c; if (h) e.innerHTML = h; return e; };
if (J && J.pastille) try { J.pastille($('qui')); } catch (e) { /* no memory */ }

/* ---------- the voice ---------- */
const CLE = 'village:muet'; try { Son.muet = localStorage.getItem(CLE) === '1' || !!(J && J.sonOuvert && J.sonOuvert() === false); } catch (e) { /* nothing kept */ }
function bouton() { $('son').setAttribute('aria-pressed', Son.muet); $('son').setAttribute('aria-label', Son.muet ? 'Remettre le son' : 'Couper le son'); } bouton();
$('son').onclick = () => { Son.muet = !Son.muet; try { localStorage.setItem(CLE, Son.muet ? '1' : '0'); } catch (e) { /* nothing kept */ } bouton(); if (Son.muet) Son.taire(); else Son.redire(); }; $('redire').onclick = () => Son.redire();

/* ---------- what is written on the screen ---------- */
let vue = null, histoire = null, bloque = false, geste = null, carte = false, pres = null, surPain = null, tournee = null;
function lien(a, dossier) { a.href = J && J.adresse ? J.adresse('../../' + dossier + '/') : '../../' + dossier + '/'; a.addEventListener('click', () => { if (window.RETOUR) RETOUR.noter('village', dossier); memoire.ecrire('lieu', vue.lieu()); }); }
const apercu = d => '../../' + (/horloge|village|plante/.test(d) ? 'jeux/apercus/' + d + '.jpg' : d + '/apercu.jpg');
function zone() {      // the part of the screen that no card covers
  const W = innerWidth, h = innerHeight, b = $('bulle').hidden || !$('bulle').offsetWidth ? null : $('bulle').getBoundingClientRect(), couche = W > h && h <= 540, bas = !$('pieces').hidden ? $('pieces').getBoundingClientRect().top - 6 : h - (carte ? 70 : 54); if (!b) return { x: 0, y: 62, w: W, h: bas - 62 };
  return couche ? { x: b.right + 6, y: 58, w: W - b.right - 12, h: max(120, (bas < 200 ? h - 10 : bas) - 58) } : { x: 0, y: b.bottom + 6, w: W, h: max(140, bas - b.bottom - 6) };
}
const recadrer = () => { if (vue) vue.cadre(zone()); document.documentElement.style.setProperty('--haut', ($('bulle').hidden ? 60 : $('bulle').getBoundingClientRect().bottom) + 'px'); };
const U = {
  bulle(t, boutons, opt = {}) {
    const b = $('bulle'); b.hidden = false; b.className = histoire && histoire.etat.moment !== 'libre' ? 'reste' : ''; $('quitter').hidden = b.className !== 'reste' || !!opt.vrai; $('dit').textContent = t; b.querySelectorAll('.dessinGens').forEach(x => x.remove()); const c = $('choix'); c.textContent = ''; let dit = t;
    (boutons || []).forEach(x => { if (x.jeu) { const a = el('a', 'bouton versjeu'); a.append(Object.assign(new Image(), { src: apercu(x.jeu), alt: '' }), el('span')); a.lastChild.textContent = x.t; lien(a, x.jeu); c.append(a); dit += ' Tu peux aussi jouer à : ' + x.t + '.'; } else { const a = el('button', 'bouton'); a.type = 'button'; a.textContent = x.t; a.onclick = () => { Son.bruit('pas'); x.f(); }; c.append(a); if (x.dire) dit += ' ' + x.dire; } });
    b.scrollTop = 0; b.classList.toggle('court', !!opt.question || !histoire || histoire.etat.moment === 'libre'); document.body.dataset.mode = opt.atelier || opt.grand ? 'atelier' : 'rue'; Son.dire(dit); etats(); recadrer();
  },
  pain(t, f, k) { surPain = f || null; const b = $('pain'); b.dataset.k = t ? 1 : ''; b.lastElementChild.textContent = t || ''; etats(); },
  attend(v) { bloque = v; },
  geste(g, cible, sur, fin) { if (geste) geste.stop(); geste = null; $('main').hidden = $('jauge').hidden = true; if (g) { recadrer(); geste = faireGeste(g, cible, sur, fin); } },
  payer(prix, sur, fin) { payer(prix, sur, fin); recadrer(); },
  chaine(etapes, fin) { chaine(etapes, fin); },
  libre() { $('chaine').hidden = $('pieces').hidden = true; accueil(true); }
};
function etats() {      // which buttons at the bottom
  const m = histoire ? histoire.etat.moment : 'libre', rue = m === 'libre' || m === 'question', volant = !!tournee && tournee.dedans(); $('pain').hidden = !rue || !vue || !$('pain').dataset.k || carte && m === 'libre' || volant; $('plan').hidden = !rue || !vue || volant; if (volant) pres = null;
  $('auto').hidden = !tournee || m !== 'libre' || carte || !$('porte').hidden; if (tournee) { const t = volant ? 'Descendre' : tournee.pres() ? 'Monter' : 'La tournée'; if ($('auto').lastElementChild.textContent !== t) $('auto').lastElementChild.textContent = t; $('auto').setAttribute('aria-pressed', volant); } $('plan').lastElementChild.textContent = carte ? 'Retour dans la rue' : 'Le plan'; $('entrer').hidden = !rue || carte || !pres || !$('porte').hidden; $('manche').hidden = $('vue').hidden = !rue || carte || !vue || vue.genre !== '3d' || !$('porte').hidden; if (pres) $('entrer').textContent = 'Entrer : ' + pres.nom;
}
function accueil(encore) {
  const m = memoire.lire('pain'); U.pain('L’histoire du pain', () => { fermer(); basculer(false); m && !encore ? histoire.reprendre(m) : histoire.commencer(); });
  U.bulle(encore ? 'Promène-toi ! Touche une rue ou une maison pour y aller.' : m ? 'Te revoilà au village ! Touche le pain pour continuer son histoire, ou promène-toi.' : 'Bienvenue au village ! Touche une rue ou une maison pour y aller. Et touche le pain, en bas, pour suivre son histoire.');
}

/* ---------- doors ---------- */
let avantPorte = null;
function ouvrir(id) {
  const L = PORTES.lieux[id]; if (!L) return; const l = PORTES.choisir(id, age), z = $('jeux'); z.textContent = ''; z.className = l.length === 1 ? 'seul' : '';
  if (!l.length) { U.bulle(nomDe(id) + '. ' + L.dit); return; }
  Son.bruit('porte'); $('porteNom').textContent = nomDe(id); $('porteDit').textContent = L.dit; l.forEach(j => { const a = el('a', 'jeu'); a.append(Object.assign(new Image(), { src: apercu(j[0]), alt: '' }), el('span')); a.lastChild.textContent = j[1]; lien(a, j[0]); z.append(a); });
  avantPorte = document.activeElement; $('bulle').hidden = true; $('voile').hidden = $('porte').hidden = false; $('fermer').focus({ preventScroll: true }); etats(); Son.dire(nomDe(id) + '. ' + L.dit + ' ' + (l.length > 1 ? 'Choisis un jeu : ' : 'Ici, tu peux jouer à : ') + l.map(j => j[1]).join('. ') + '.');
}
function fermer() { if ($('porte').hidden) return; $('voile').hidden = $('porte').hidden = true; Son.taire(); etats(); recadrer(); if (avantPorte && avantPorte.focus) avantPorte.focus({ preventScroll: true }); }
$('fermer').onclick = $('voile').onclick = fermer; addEventListener('keydown', e => { if (e.key === 'Escape') { fermer(); if (carte) basculer(false); } });
$('quitter').onclick = () => { memoire.ecrire('pain', null); $('chaine').hidden = $('pieces').hidden = true; histoire.quitter(); };
$('pain').onclick = () => { if (bloque || !surPain) return; Son.bruit('porte'); surPain(); }; $('entrer').onclick = () => { if (pres) choisir(pres.id); };

// the child has touched a building, or a place
function choisir(id) {
  if (bloque) return; basculer(false); if (histoire.vers(id)) return; if (/^maison\d|fermier/.test(id)) { vue.allerA(id, () => U.bulle('Toc, toc, toc ! Il n’y a personne pour le moment.')); return; } $('bulle').hidden = true; vue.allerA(id, () => ouvrir(id));
}
/* ---------- the people one meets (joueurs/foule3d.js, joueurs/rencontres.js) ---------- */
let presVan = false, foule1 = null, quiParle = null, dessins = {}; const paroles = {}, entendu = {}; function saluer(i) { const g = foule1.ou(i), m = vue.monde, d = hypot(g.x - m.pos.x, g.z - m.pos.z); foule1.parler(i); if (d < 2.4) return rencontrer(i); const k = 1.2 / d; if (vue.aller(g.x + (m.pos.x - g.x) * k, g.z + (m.pos.z - g.z) * k)) { const vu = setInterval(() => { if (foule1.attend() !== i) { clearInterval(vu); return; } if (m.marche()) return; clearInterval(vu); if (hypot(g.x - m.pos.x, g.z - m.pos.z) < 3) rencontrer(i); else foule1.parler(null); }, 120); } else foule1.parler(null); }
function rencontrer(i) { const g = foule1.ou(i), l = memoire.lire('gens'), vus = l && typeof l === 'object' ? l : {}, x = paroles[i] || (paroles[i] = quiParle(i, g.s, 'village', vus, entendu)), r = x.r; entendu[r[0]] = 1; foule1.parler(i); { const m = vue.monde; m.regarder(Math.atan2(g.x - m.pos.x, g.z - m.pos.z) + .75); m.tourner(Math.atan2(g.x - m.pos.x, g.z - m.pos.z)); } const fin = () => { foule1.parler(null); $('bulle').hidden = true; recadrer(); etats(); };
  U.bulle(x.qui + ' : ' + r[3], r[4].map(c => ({ t: c[0], f: () => { vus[r[0]] = 1; memoire.ecrire('gens', vus); entendu['fait' + i] = 1; delete paroles[i]; foule1.saluer(i); U.bulle(c[1], [{ t: 'Au revoir !', f: fin }], { question: true }); } })), { question: true });
  if (dessins[r[0]]) $('dit').insertAdjacentHTML('afterend', dessins[r[0]]); }
function toucher(x) {
  if (bloque || tournee && tournee.dedans()) return; if (foule1) foule1.parler(null); if (x.gens !== undefined) return histoire.etat.moment === 'libre' && saluer(x.gens); if (x.id) return choisir(x.id); const c = P.champ; if (x.x > c[0] - 1 && x.x < c[2] + 1 && x.z > c[1] - 1 && x.z < c[3] + 1) return choisir('champ'); const k = P.lieux[0]; if (hypot(x.x - k.p[0], x.z - k.p[1]) < 1.6) return choisir('carrefour'); basculer(false); if (histoire.etat.moment === 'libre') $('bulle').hidden = true; Son.bruit('pas'); vue.aller(x.x, x.z); etats();
}

/* ---------- the map: the same village, seen from above ---------- */
function basculer(v) { if (carte === v || !vue) return; carte = v; pres = null; vue.carte(v); document.body.classList.toggle('haut', v); $('noms').hidden = !v; if (v) { if (histoire.etat.moment === 'libre') $('bulle').hidden = true; noms(); Son.dire(histoire.etat.moment === 'question' ? 'Voilà tout le village. Où veux-tu aller ?' : 'Voilà tout le village. Touche un endroit pour y aller.'); } etats(); recadrer(); }
$('plan').onclick = () => { if (bloque) return; Son.bruit('pas'); basculer(!carte); };
let etiquettes = null;
function noms() {
  const z = $('noms'); if (!etiquettes) { z.innerHTML = '<svg aria-hidden="true"></svg>'; etiquettes = lieux.filter(l => l.id !== 'fournil').map(l => { const b = el('button', 'nom'); b.type = 'button'; b.textContent = l.nom.replace(/^(La |Le |Les |L’)/, (m, a) => a).replace('Le champ de blé', 'Le champ'); b.onclick = e => { e.stopPropagation(); choisir(l.id); }; z.append(b); return { l, b }; }); P.sorties.forEach(s => { const b = el('span', 'route'); b.textContent = 'vers ' + s.nom.replace(/^Le /, 'le ').replace(/^La /, 'la '); z.append(b); etiquettes.push({ s, b }); }); if (vue.genre === '3d') z.append(el('i', 'toi')); }
  poserNoms();
}
function poserNoms() {      // each name on its building; names that touch are pushed apart
  if (!carte || !etiquettes) return; const W = innerWidth, Z = zone(), L = etiquettes.filter(e => e.l).map(e => { const p = vue.surPlan(e.l.c || (e.l.id === 'champ' ? [64, 19] : [-12.6, 4.4])); const w = e.b.offsetWidth, h = e.b.offsetHeight; return { e, w, h, x: p.x - w / 2, y: p.y - h / 2 + (e.l.c ? 10 : 0), x0: p.x - w / 2, y0: p.y - h / 2 }; });
  for (let n = 0; n < 400; n++) { let k = 0; if (n < 260) L.forEach(a => { a.x += (a.x0 - a.x) * .06; a.y += (a.y0 - a.y) * .06; }); for (let i = 0; i < L.length; i++) for (let j = i + 1; j < L.length; j++) { const a = L[i], b = L[j], u = min(a.x + a.w, b.x + b.w) - max(a.x, b.x) + 4, v = min(a.y + a.h, b.y + b.h) - max(a.y, b.y) + 4; if (u <= 0 || v <= 0) continue; k = 1; if (n > 330 && n % 3 ? n % 3 === 1 : v < u) { const s = (a.y + a.h / 2 < b.y + b.h / 2 ? -1 : 1) * v / 2; a.y += s; b.y -= s; } else { const s = (a.x + a.w / 2 < b.x + b.w / 2 ? -1 : 1) * u / 2; a.x += s; b.x -= s; } } L.forEach(a => { a.x = max(4, min(W - a.w - 4, a.x)); a.y = max(Z.y, min(Z.y + Z.h - a.h, a.y)); }); if (!k && n >= 260) break; }
  $('noms').querySelector('svg').innerHTML = L.map(a => { const x = a.x0 + a.w / 2, y = a.y0 + a.h / 2, u = max(a.x + 8, min(a.x + a.w - 8, x)), v = max(a.y + 8, min(a.y + a.h - 8, y)); return hypot(u - x, v - y) < 10 ? '' : '<path d="M' + u + ' ' + v + 'L' + x + ' ' + y + '"/><circle cx="' + x + '" cy="' + y + '" r="5"/>'; }).join('');      // a name pushed aside stays tied to its place
  L.forEach(a => { a.e.b.style.transform = 'translate(' + Math.round(a.x) + 'px,' + Math.round(a.y) + 'px)'; });
  etiquettes.filter(e => e.s).forEach(e => { const p = vue.surPlan(e.s.p), w = e.b.offsetWidth, x = max(4, min(W - w - 4, p.x - w / 2)), y = p.y - 34, pris = L.some(a => x < a.x + a.w && x + w > a.x && y < a.y + a.h && y + 22 > a.y); e.b.style.visibility = pris || y < Z.y || y > Z.y + Z.h - 20 ? 'hidden' : ''; e.b.style.transform = 'translate(' + Math.round(x) + 'px,' + Math.round(y) + 'px)'; });
  const moi = $('noms').querySelector('.toi'), p = vue.surPlan([vue.lieu().x, vue.lieu().z]); if (moi) moi.style.transform = 'translate(' + p.x + 'px,' + p.y + 'px)';
}

/* ---------- gestures: the finger moves, something happens; a simple tap or the space bar also works ---------- */
function faireGeste(g, c, sur, fin) {
  let p = 0, bas = null, trait = 0, fini = false, dernier = 0; const m = $('main'), bruit = { coupe: 'coupe', tranche: 'coupe', monte: 'eau', tourne: 'pate', horloge: 'tic', pousse: 'four' }[g], W = min(innerWidth, 700), h = min(innerHeight, 700);
  const suivre = () => { const q = c(), Z = zone(), x = max(Z.x + 44, min(Z.x + Z.w - 44, q.x)), y = max(Z.y + 40, min(Z.y + Z.h - 60, q.y)); m.style.left = x + 'px'; m.style.top = y + 'px'; }; m.dataset.g = g; suivre(); m.hidden = $('jauge').hidden = false; $('jauge').firstChild.style.transform = 'scaleX(0)';
  function plus(d, x, y) { if (fini) return; p = min(1, p + d); $('jauge').firstChild.style.transform = 'scaleX(' + p + ')'; sur(p, x, y); const t = performance.now(); if (t - dernier > 230) { dernier = t; Son.bruit(bruit); } if (p > .12) m.style.opacity = 0; if (p >= 1) { fini = true; fin(); } }
  m.style.opacity = 1; m.onclick = e => { if (!e.detail) plus(g === 'tranche' ? .5 : .2); };      // the keyboard; a finger is counted by doigt()
  const D = { type: g, suivre() { if (!bas && p < .12) suivre(); }, stop() { fini = true; m.hidden = $('jauge').hidden = true; m.onclick = null; },
    doigt(quoi, x, y) { if (fini) return; if (quoi === 'bas') { bas = [x, y, x, y]; trait = 0; return; } if (!bas) return; const dx = x - bas[0], dy = y - bas[1], d = hypot(dx, dy); bas[0] = x; bas[1] = y;
      if (quoi === 'leve') { bas = null; if (trait < 10) plus(g === 'tranche' ? .25 : .1, x, y); return; } trait += d; if (g === 'coupe') plus(d / (W * 1.9), x, y); else if (g === 'monte') plus(max(0, -dy) / (h * .32)); else if (g === 'pousse') plus((max(0, -dy) + max(0, dx) * .5) / (h * .3)); else if (g === 'tranche') { if (trait > 70 && trait < 1e6) { trait = 1e6; plus(.5, x, y); } } else plus(d / (W * 2.3), x, y); } };
  return D;
}
$('main').addEventListener('pointerdown', e => { if (geste) { e.preventDefault(); geste.doigt('bas', e.clientX, e.clientY); try { $('main').setPointerCapture(e.pointerId); } catch (x) { /* a robot */ } } }); $('main').addEventListener('pointermove', e => { if (geste && e.buttons) geste.doigt('glisse', e.clientX, e.clientY); }); $('main').addEventListener('pointerup', e => { if (geste) geste.doigt('leve', e.clientX, e.clientY); });

/* ---------- the shop ---------- */
function dessinPiece(c) { const deux = c >= 100, fort = c === 200, or = '#e9b93f', ar = '#d5dade'; return '<svg viewBox="0 0 56 56" aria-hidden="true"><circle cx="28" cy="28" r="27" fill="#8a6b1e"/><circle cx="28" cy="28" r="25" fill="' + (deux ? fort ? ar : or : or) + '"/>' + (deux ? '<circle cx="28" cy="28" r="17" fill="' + (fort ? or : ar) + '"/>' : '<circle cx="28" cy="28" r="21" fill="none" stroke="#c79526" stroke-width="2"/>') + '<text x="28" y="34">' + (deux ? c / 100 + ' €' : c + ' c') + '</text></svg>'; }
function payer(prix, sur, fin) {
  const z = $('pieces'); z.hidden = false; z.innerHTML = '<div class="rang donne" aria-label="Sur la soucoupe"></div><div class="rang bourse"></div>'; const donne = z.firstChild, bourse = z.lastChild, titre = el('b'); let l = [];
  const ok = el('button', 'bouton'); ok.id = 'paie'; ok.type = 'button'; ok.textContent = 'Je paie';
  function dessine() { const s = l.reduce((a, b) => a + b.dataset.c * 1, 0); titre.textContent = s ? H.euros(s) : 'Touche les pièces à donner'; donne.append(titre, ok); sur(l); ok.disabled = !s; ok.style.opacity = s ? 1 : .45; }
  prix.pieces.forEach(c => { const b = el('button', 'piece', dessinPiece(c)); b.type = 'button'; b.dataset.c = c; b.setAttribute('aria-label', H.euros(c)); b.onclick = () => { Son.bruit('piece'); if (l.includes(b)) { l = l.filter(x => x !== b); bourse.append(b); } else { l.push(b); donne.prepend(b); } dessine(); if (l.includes(b)) Son.dire(H.euros(l.reduce((a, x) => a + +x.dataset.c, 0))); }; bourse.append(b); });
  ok.onclick = () => { const s = l.reduce((a, b) => a + +b.dataset.c, 0), d = prix.cents - s; if (!d) { ok.onclick = null; z.hidden = true; Son.dire('Merci ! Voilà ton pain.'); return fin(); } Son.bruit('non'); U.bulle(d > 0 ? 'Il manque encore ' + H.euros(d) + '. Ajoute une pièce.' : 'C’est trop : ' + H.euros(-d) + ' de trop. Touche une pièce de la soucoupe pour la reprendre.', null, { atelier: true }); }; dessine();
}

/* ---------- the whole chain, to put back in order ---------- */
function chaine(etapes, fin) {
  const z = $('chaine'), A = $('cases'), B = $('cartes'); z.hidden = false; A.textContent = B.textContent = ''; let n = 0; etapes.forEach((e, i) => { A.append(el('div', 'case', i + 1)); });
  const ordre = etapes.map((e, i) => i); for (let i = ordre.length - 1; i; i--) { const j = Math.floor(Math.random() * (i + 1)); [ordre[i], ordre[j]] = [ordre[j], ordre[i]]; } if (ordre.every((x, i) => x === i)) ordre.reverse();
  ordre.forEach(i => { const e = etapes[i], c = el('button', 'carte'); c.type = 'button'; c.dataset.i = i; c.append(Object.assign(new Image(), { src: 'images/' + e.id + '.webp', alt: '', width: 320, height: 240 }), el('span')); c.lastChild.textContent = e.nom;
    c.onclick = () => { if (c.parentNode !== B) return; if (i === n) { Son.bruit('juste'); A.children[n].textContent = ''; A.children[n].append(c); c.disabled = true; n++; if (n === etapes.length) setTimeout(fin, window.VITE ? 50 : 1300); else Son.dire(e.nom + '. Et après ?'); } else { Son.bruit('non'); c.classList.remove('non'); void c.offsetWidth; c.classList.add('non'); U.bulle(n ? 'Pas encore. Après « ' + etapes[n - 1].nom + ' », où va-t-on ?' : 'Pas encore. Le pain commence par une plante.', null, { grand: true }); } }; B.append(c); }); recadrer();
}

/* ---------- opening ---------- */
async function troisD() {
  const { creerMonde } = await import('./monde.js?v=4'), ateliers = await import('./ateliers.js?v=2'), gens = await import('./gens.js'); let A = null;
  const m = await creerMonde($('toile'), { joueur: joueur || { perso: 'renard', couleur: '#e2543b', tenue: {} }, calme, touche: x => { if (!geste && !document.body.dataset.atelier) toucher(x); }, doigt: (k, x, y) => { if (!geste) return false; geste.doigt(k, x, y); return true; }, occupe: () => bloque || !$('porte').hidden || carte, perdu: () => location.reload(), gens: r => foule1 && !A && histoire && histoire.etat.moment === 'libre' ? foule1.touche(r) : null,
    image: () => { if (geste) geste.suivre(); if (carte && (m.recadre = (m.recadre || 0) + 1) % 6 === 0) poserNoms(); if (tournee && !tournee.dedans() && tournee.pres() !== presVan) { presVan = !presVan; etats(); } if (!A && !carte && !m.marche() && $('porte').hidden && !bloque && !(tournee && tournee.dedans())) { let r = null, D = 2.6; for (const l of lieux) { if (l.id === 'fournil' && histoire.etat.moment === 'libre') continue; const s = m.seuil(l.id), d = hypot(m.pos.x - s[0], m.pos.z - s[1]); if (d < D) { D = d; r = l; } } if ((r && r.id) !== (pres && pres.id)) { pres = r; etats(); } } else if (pres && m.marche()) { pres = null; etats(); } } });
  const v = { genre: '3d', monde: m, lieu: () => ({ x: m.pos.x, z: m.pos.z, a: m.cap() }), aller: (x, z) => m.aller(x, z), allerA: (id, f) => m.allerA(id, f), guider: id => m.guider(id), porter: n => m.porter(n), cadre: z => m.cadre(z), carte: b => m.vue(b ? 'haut' : 'rue'), surPlan: p => m.ecran(p[0], 0, p[1]),
    async atelier(id) { document.body.dataset.atelier = id; A = await ateliers.atelier(m, id, { calme, boulanger: gens.boulanger, zone }); window.ATELIER = A; return A; }, sortir() { if (!A) return; A.sortir(); A = null; delete document.body.dataset.atelier; } };
  // the stick and the three views, as in the open city (jeu-ville/jeu.js): 1 from behind, 2 through the eyes, 0 free
  const MA = $('manche'), lache = () => { MA.dataset.d = ''; m.manche(0, 0); MA.firstElementChild.style.transform = ''; }, pousse = e => { const r = MA.getBoundingClientRect(), R = r.width / 2; let x = (e.clientX - r.left - R) / (R * .8), y = (e.clientY - r.top - R) / (R * .8); const d = hypot(x, y); if (d > 1) { x /= d; y /= d; } m.manche(x, y); MA.firstElementChild.style.transform = `translate(${x * R * .62}px,${y * R * .62}px)`; };
  MA.addEventListener('pointerdown', e => { MA.dataset.d = e.pointerId; try { MA.setPointerCapture(e.pointerId); } catch (x) { /* a robot's finger */ } pousse(e); e.preventDefault(); }); MA.addEventListener('pointermove', e => { if (String(e.pointerId) === MA.dataset.d) pousse(e); }); ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(t => MA.addEventListener(t, lache)); MA.addEventListener('touchmove', e => e.preventDefault(), { passive: false });
  const VUES = ['Vue libre : tourne autour de toi avec le doigt.', 'Vue de dos : pousse vers le haut pour avancer, à gauche et à droite pour tourner.', 'Par tes yeux : tu vois ce que voit ton personnage.'], voir = n => { m.perso(n); $('vue').dataset.v = n; };
  try { const n = +localStorage.getItem('village:vue'); if (localStorage.getItem('village:vue') !== null && n >= 0 && n < 3) voir(n); } catch (e) { /* nothing kept */ }
  const VUESA = ['Vue libre : tourne autour de la camionnette avec le doigt.', 'Vue de derrière la camionnette.', 'Au volant : tu vois la route comme celui qui conduit.'];
  $('vue').onclick = () => { const n = (m.perso() + 1) % 3; voir(n); try { localStorage.setItem('village:vue', n); } catch (e) { /* nothing kept */ } Son.bruit('pas'); if (tournee && tournee.dedans()) Son.dire(VUESA[n]); else if (!histoire || histoire.etat.moment === 'libre') U.bulle(VUES[n]); };
  // the baker's round: a van to get into (tournee.js); it comes a little after the village, with the car of the open city
  setTimeout(async () => { try { const T = (await import('./tournee.js?v=1')).creer(m, { U, Son, age, memoire, foule: () => foule1, libre: () => !!histoire && histoire.etat.moment === 'libre' && !carte && !A, change: etats, dehors: () => accueil(true), paye() { try { const j = J && J.actif(); if (j) J.recompenser(j.id, 'ile-des-jeux', 'village tournee', 'Le village : la tournée du boulanger', 2); } catch (e) { /* no player */ } } }); window.TOURNEE = tournee = T; etats(); } catch (e) { if (window.console) console.warn('no van: ' + e.message); } }, q.has('vite') ? 300 : 2200);
  $('auto').onclick = () => { if (bloque || !tournee) return; if (tournee.dedans()) return tournee.descendre(); if (tournee.pres()) return tournee.monter(); const c = tournee.cote(); Son.bruit('pas'); $('bulle').hidden = true; if (c) m.aller(c[0], c[1], () => { if (tournee.pres()) tournee.monter(); }, true); };
  const l = memoire.lire('lieu'); if (l && isFinite(l.x)) { const p = m.carte.proche(l.x, l.z); if (p) m.placer(p[0], p[1], l.a + Math.PI); }
  setTimeout(() => { gens.peupler(m, { calme, peu: q.has('peu') }); }, 1200); setTimeout(async () => { [quiParle, dessins] = (await Promise.all([import('../../joueurs/rencontres.js?v=1'), import('../../joueurs/rencontres-dessins.js?v=1')])).map((m, i) => i ? m.DESSINS : m.choisir); if (!q.has('peu')) window.FOULE = foule1 = gens.promeneurs(m, { calme, cache: () => !!A, dit: i => histoire && histoire.etat.moment === 'libre' && !entendu['fait' + i] }); }, 1500); setTimeout(() => ateliers.precharger().catch(() => 0), 5000); m.lancer(); return v;
}
(async () => {
  try { if (q.has('plat')) throw new Error('drawn map asked for'); const e = document.createElement('canvas'), g = e.getContext('webgl2'); if (!g) throw new Error('no WebGL'); const x = g.getExtension('WEBGL_lose_context'); if (x) x.loseContext(); vue = await troisD(); }
  catch (e) { if (!q.has('plat') && window.console) console.warn('drawn map: ' + e.message); $('toile').remove(); vue = await (await import('./carte.js')).creerCarte($('plat'), { P, C, toucher, geste: () => geste, calme, age }); }
  histoire = H.creer(U, vue, { age, memoire: m => memoire.ecrire('pain', m), payer(quoi, n) { try { const j = J && J.actif(); if (j) J.recompenser(j.id, 'ile-des-jeux', quoi, 'Le village : l’histoire du pain', n); } catch (e) { /* no player */ } } });
  $('arrive').remove(); accueil(); addEventListener('resize', () => { recadrer(); if (carte) { poserNoms(); setTimeout(poserNoms, 700); } }); window.VUE = vue; window.HISTOIRE = histoire; window.pret = 1;
})();
