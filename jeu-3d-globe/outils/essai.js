/* Jouer toutes les missions d'un âge jusqu'au bout, au doigt, comme un enfant.
 *
 *   python3 -m http.server 8801                       # à la racine du site
 *   node outils/essai.js <âge> <largeur> <hauteur> [dossier des captures] [erreurs]
 *   node outils/essai.js 7 844 390 captures/ 1        # « 1 » : fait exprès une erreur à chaque étape
 *
 * Le script ne triche pas : il fait glisser le globe avec de vrais événements tactiles jusqu'à voir la réponse, puis
 * la touche. Il décide lui-même où est la bonne réponse (à partir de donnees.js et de textures/lieux.png), sans demander
 * au jeu. Il échoue s'il voit une erreur ou un avertissement dans la console, une requête ratée ou externe (hors
 * polices), un bouton hors de l'écran ou trop petit pour un doigt, un texte coupé, deux éléments de l'interface qui se
 * chevauchent, une réponse cachée par l'interface, une progression non gardée ou un paquet de cartes donné deux fois. */
const fs = require('fs');
const { ouvrir, accueil, pause } = require('./commun.js');

const age = +(process.argv[2] || 4), L = +(process.argv[3] || 1180), H = +(process.argv[4] || 820);
const dossier = process.argv[5] || '', expres = process.argv[6] === '1';
if (dossier) fs.mkdirSync(dossier, { recursive: true });
const nomTaille = L + 'x' + H;
const defauts = [];
const noter = t => { if (!defauts.includes(t)) { defauts.push(t); console.log('  ✗ ' + t); } };

/* ---- ce qui tourne dans la page ---- */
async function installer(page) {
  await page.evaluate(async () => {
    const D = await import('./donnees.js'), Tr = await import('./terre.js');
    const RAD = Math.PI / 180, toile = document.getElementById('toile');
    const v3 = (lat, lon) => [Math.cos(lat * RAD) * Math.cos(lon * RAD), Math.sin(lat * RAD), -Math.cos(lat * RAD) * Math.sin(lon * RAD)];
    const ecart = (a, b, c, d) => { const p = v3(a, b), q = v3(c, d); return Math.acos(Math.max(-1, Math.min(1, p[0] * q[0] + p[1] * q[1] + p[2] * q[2]))) / RAD; };
    const dans = (a, lat, lon) => { let d = false; for (let i = 0, j = a.length - 2; i < a.length; j = i, i += 2) { const xi = a[i], yi = a[i + 1], xj = a[j], yj = a[j + 1]; if ((yi > lat) !== (yj > lat) && lon < (xj - xi) * (lat - yi) / (yj - yi) + xi) d = !d; } return d; };
    const pays = (lat, lon) => { if (D.ENCLAVES.some(e => dans(e.contour, lat, lon))) return null; for (const id in Tr.PAYS) for (const a of Tr.PAYS[id]) if (dans(a, lat, lon)) return id; return null; };
    const ligne = (pts, lat, lon) => { let m = 1e9; for (let i = 0; i < pts.length - 1; i++) for (let k = 0; k <= 6; k++) { const t = k / 6; m = Math.min(m, ecart(lat, lon, pts[i][0] + (pts[i + 1][0] - pts[i][0]) * t, pts[i][1] + (pts[i + 1][1] - pts[i][1]) * t)); } return m; };
    const terre = c => c >= 1 && c <= 7;
    /* la bonne réponse, jugée sévèrement (sans la tolérance que le jeu accorde aux gros doigts) */
    function bon(c, h) {
      switch (c.g) {
        case 'parallele': return Math.abs(h.lat - c.lat) <= 2.5;
        case 'meridien': return ecart(h.lat, h.lon, h.lat, c.lon) <= 2.5 && Math.abs(h.lat) < 75;
        case 'terre': return terre(h.code);
        case 'mer': return !terre(h.code);
        case 'froid': return h.lat >= 68 || h.lat <= -62;
        case 'desert': return terre(h.code) && ((h.lat > 16 && h.lat < 31 && h.lon > -14 && h.lon < 55) || (h.lat > -29 && h.lat < -21 && h.lon > 118 && h.lon < 140));
        case 'sahara': return h.code === 3 && h.lat > 16 && h.lat < 31 && h.lon < 34;
        case 'continent': case 'ocean': return h.code === c.code;
        case 'pays': return pays(h.lat, h.lon) === c.id;
        case 'zone': return ecart(h.lat, h.lon, c.lat, c.lon) <= c.rayon * 0.8;
        case 'ligne': return ligne(c.pts, h.lat, h.lon) <= c.tol * 0.6;
        case 'fleuve': return ligne(Tr.FLEUVES[c.id], h.lat, h.lon) <= 1.2;
        case 'equateur': return Math.abs(h.lat) <= 2.5;
        case 'nuit': return h.jour < -0.12;
      }
      return false;
    }
    const mission = () => { const e = __globe.etat(); return D.MISSIONS[e.age][e.iMission]; };
    const etape = () => { const e = __globe.etat(), m = mission(); return m && m.etapes[e.iEtape]; };
    const libre = (x, y) => document.elementFromPoint(x, y) === toile;
    window.__essai = {
      /* où toucher : le point de la bonne zone le plus loin de ses bords ; faux : un endroit du globe qui n'est pas la réponse */
      viser(faux) {
        const et = etape(), c = et.cible, m = __globe.monde, pas = 8, pts = [];
        if (c.g === 'animal') {
          const a = m.animaux.find(x => x.id === c.id);
          if (!faux) return a.devant && libre(a.ex, a.ey) ? { x: a.ex, y: a.ey } : null;
        }
        const nx = Math.floor(innerWidth / pas), ny = Math.floor(innerHeight / pas), g = new Uint8Array(nx * ny);
        for (let j = 0; j < ny; j++) for (let i = 0; i < nx; i++) {
          const x = i * pas + pas / 2, y = j * pas + pas / 2, h = m.viser(x, y);
          if (h.dehors || !libre(x, y)) continue;
          if (h.animal) { g[j * nx + i] = 3; continue; }
          const face = Math.hypot(x - m.vue.cx, y - m.vue.cy) / m.vue.rayonPx;
          if (face > 0.93) continue;                    // tout au bord du disque, on ne voit presque rien
          g[j * nx + i] = (c.g === 'animal' ? false : bon(c, h)) ? 1 : 2;
        }
        const veut = faux ? 2 : 1; let mieux = null, score = -1;
        for (let j = 0; j < ny; j++) for (let i = 0; i < nx; i++) {
          if (g[j * nx + i] !== veut) continue;
          let r = 0; boucle: for (r = 1; r < 14; r++) for (let b = -r; b <= r; b++) for (let a = -r; a <= r; a++) {
            if (Math.max(Math.abs(a), Math.abs(b)) !== r) continue;
            const ii = i + a, jj = j + b; if (ii < 0 || jj < 0 || ii >= nx || jj >= ny || g[jj * nx + ii] !== veut) break boucle;
          }
          if (r > score) { score = r; mieux = { x: i * pas + pas / 2, y: j * pas + pas / 2, large: (2 * r - 1) * pas }; }
        }
        return mieux;
      },
      /* vers où faire tourner le globe pour voir la réponse */
      indice() {
        const et = etape(), c = et.cible || {}, v = et.vue;
        if (c.g === 'animal') { const a = D.ANIMAUX.find(x => x.id === c.id); return [a.lat, a.lon]; }
        if (v) return [v[3] != null ? v[3] : v[0], v[4] != null ? v[4] : v[1]];
        return { froid: [80, 0], desert: [23, 10], terre: [10, 20], mer: [0, -30] }[c.g] || null;
      },
      /* le glissement du doigt (en points d'écran) qui amène ce lieu au milieu */
      chemin(lat, lon) {
        const v = __globe.monde.vue, dLon = ((lon - v.lon + 540) % 360) - 180, dLat = Math.max(-70, Math.min(70, lat)) - v.lat;
        return { dx: -dLon * RAD * v.rayonPx * Math.max(0.45, Math.cos(v.lat * RAD)), dy: dLat * RAD * v.rayonPx, cx: v.cx, cy: v.cy, r: v.rayonPx };
      },
      depart() {    // un endroit du globe où poser le doigt pour le faire tourner
        const v = __globe.monde.vue;
        for (const [a, b] of [[0, 0], [0, 0.3], [0, -0.3], [0.3, 0], [-0.3, 0], [0.4, 0.4], [-0.4, 0.4], [0, 0.6], [0.6, 0], [-0.6, 0]]) { const x = v.cx + a * v.rayonPx, y = v.cy + b * v.rayonPx; if (libre(x, y)) return { x, y }; }
        return null;
      },
      etape() { const et = etape(); return et && { type: et.type, g: et.cible && et.cible.g, vers: et.vers, heure: et.heure, lieu: et.lieu, texte: et.texte, aide: et.aide, bravo: et.bravo, choix: et.choix && et.choix.map(c => ({ t: c.t, ok: !!c.ok, aide: c.aide })) }; },
      nMissions: a => D.MISSIONS[a].length, idMissions: a => D.MISSIONS[a].map(m => m.id),
      /* l'interface tient-elle dans l'écran ? */
      verifier() {
        const P = [], W = innerWidth, Ht = innerHeight;
        const vu = el => { if (!el || el.hidden) return false; const s = getComputedStyle(el); if (s.display === 'none' || s.visibility === 'hidden') return false; const r = el.getBoundingClientRect(); return r.width > 0 && r.height > 0 && !el.closest('[hidden]'); };
        const nom = el => el.id ? '#' + el.id : (el.className ? '.' + String(el.className).split(' ')[0] + ' ' : '') + '« ' + (el.textContent || '').trim().slice(0, 24) + ' »';
        const boutons = [...document.querySelectorAll('button, a')].filter(vu);
        for (const b of boutons) {
          const r = b.getBoundingClientRect();
          if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > Ht + 1) { const boite = b.closest('.carte, .panneau'); if (!boite || boite.scrollHeight <= boite.clientHeight + 1) P.push('hors écran : ' + nom(b) + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round)); }
          if (Math.min(r.width, r.height) < 44) P.push('trop petit pour un doigt (' + Math.round(r.width) + '×' + Math.round(r.height) + ') : ' + nom(b));
          if (b.id !== 'bPasseport' && b.scrollWidth > b.clientWidth + 2) P.push('texte coupé dans ' + nom(b));
        }
        for (const id of ['mTexte', 'bTexte', 'qQuestion', 'qAide', 'tTexte', 'tTitre', 'fTexte', 'pLecture', 'mNum']) { const e = document.getElementById(id); if (!vu(e)) continue; const r = e.getBoundingClientRect(), c = (e.closest('.carte, #mission, #bulle, .panneau') || document.body).getBoundingClientRect(); if (e.scrollWidth > e.clientWidth + 2 || r.left < c.left - 1 || r.right > c.right + 1 || r.top < c.top - 1 || r.bottom > c.bottom + 1) P.push('texte coupé : #' + id); }
        for (const c of document.querySelectorAll('.carte, .panneau')) if (vu(c)) { if (c.scrollHeight > c.clientHeight + 2) P.push('il faut faire défiler ' + nom(c) + ' (' + c.scrollHeight + ' > ' + c.clientHeight + ')'); const r = c.getBoundingClientRect(); if (r.right > W + 1 || r.bottom > Ht + 1 || r.left < -1 || r.top < -1) P.push('dépasse de l’écran : ' + nom(c)); }
        const R = s => [...document.querySelectorAll(s)].filter(vu).map(e => ({ e, r: e.getBoundingClientRect() }));
        const croise = (a, b) => a.left < b.right - 1 && b.left < a.right - 1 && a.top < b.bottom - 1 && b.top < a.bottom - 1;
        const paires = [['#mission', '#barre > *'], ['#bulle', '#outils button, #zoom button, #saisons, #mission'], ['#saisons', '#outils button, #zoom button'], ['#quiz .carte', '#mission, #barre > *'], ['#etiquettes span', '#nulle']];
        for (const [a, b] of paires) for (const x of R(a)) for (const y of R(b)) if (croise(x.r, y.r)) P.push('se chevauchent : ' + nom(x.e) + ' et ' + nom(y.e));
        return P;
      },
      /* quelle part du disque du globe l'interface cache-t-elle ? */
      cache() {
        const v = __globe.monde.vue; let n = 0, c = 0;
        const boites = [...document.querySelectorAll('#mission, #bulle, #quiz .carte, #outils button, #zoom button, #saisons, #barre > *, #tampon .carte, #passeport .carte')].filter(e => !e.closest('[hidden]') && e.getBoundingClientRect().width).map(e => e.getBoundingClientRect());
        for (let a = -0.95; a <= 0.95; a += 0.1) for (let b = -0.95; b <= 0.95; b += 0.1) { if (a * a + b * b > 0.9) continue; n++; const x = v.cx + a * v.rayonPx, y = v.cy + b * v.rayonPx; if (x < 0 || y < 0 || x >= innerWidth || y >= innerHeight || boites.some(r => x >= r.left && x <= r.right && y >= r.top && y <= r.bottom)) c++; }
        return { part: c / n, rayon: Math.round(v.rayonPx), cx: Math.round(v.cx), cy: Math.round(v.cy) };
      }
    };
  });
}

(async () => {
  const debut = Date.now();
  const { nav, page, doigts, soucis } = await ouvrir(L, H, age === 9 ? { avant: () => { if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: '12' }] })); } } : {});
  const lot = age === 4 ? 4 : 7;
  await accueil(page, '?q=' + (process.env.GLOBE_Q || '2'));      // la plus légère : ici le rendu est logiciel, et la mise en page n'en dépend pas
  await installer(page);
  const etat = () => page.evaluate(() => __globe.etat());
  let n = 0;
  const photo = async nom => { if (dossier) await page.screenshot({ path: dossier + '/' + age + '-' + nomTaille + '-' + String(++n).padStart(2, '0') + '-' + nom + '.jpg', type: 'jpeg', quality: 72 }); };
  const verifier = async ou => { (await page.evaluate(() => __essai.verifier())).forEach(p => noter(ou + ' : ' + p)); };
  const visible = sel => page.evaluate(s => { const e = document.querySelector(s); return !!e && !e.hidden && !e.closest('[hidden]') && e.getBoundingClientRect().width > 0; }, sel);
  /* toucher un bouton en son milieu, en vérifiant que rien ne le recouvre */
  const appuyer = async (sel, ou) => {
    const p = await page.evaluate(s => { const e = document.querySelector(s); if (!e) return null; const r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, t = document.elementFromPoint(x, y); return { x, y, ok: !!t && (t === e || e.contains(t)), sur: t && (t.id || t.tagName) }; }, sel);
    if (!p) { noter(ou + ' : bouton introuvable ' + sel); return false; }
    if (!p.ok) noter(ou + ' : ' + sel + ' est recouvert par ' + p.sur);
    await doigts.toucher(p.x, p.y); return true;
  };
  const repos = async () => { await page.waitForFunction(() => { const v = __globe.monde.vue; return !v.anim && Math.abs(v.vLon) + Math.abs(v.vLat) < 0.5; }, null, { timeout: 15000 }).catch(() => {}); };
  /* faire tourner le globe, doigt posé, jusqu'à amener un lieu vers le milieu */
  const tourner = async (lat, lon) => {
    for (let k = 0; k < 8; k++) {
      const c = await page.evaluate(([a, b]) => __essai.chemin(a, b), [lat, lon]);
      if (Math.hypot(c.dx, c.dy) < Math.max(c.r * 0.09, 20)) return;      // un glissé plus court compterait comme un toucher, donc comme une réponse
      const d = await page.evaluate(() => __essai.depart()); if (!d) { noter('aucun endroit libre du globe où poser le doigt'); return; }
      const f = Math.min(1, c.r * 0.9 / Math.hypot(c.dx, c.dy));
      let x1 = d.x + c.dx * f, y1 = d.y + c.dy * f;
      x1 = Math.max(4, Math.min(L - 4, x1)); y1 = Math.max(4, Math.min(H - 4, y1));
      await doigts.poser([[d.x, d.y]]);
      for (let i = 1; i <= 8; i++) { await pause(18); await doigts.bouger([[d.x + (x1 - d.x) * i / 8, d.y + (y1 - d.y) * i / 8]]); }
      await pause(160); await doigts.lever();           // le doigt s'arrête avant de se lever : le globe ne doit pas repartir
      await repos();
    }
  };

  await verifier('accueil'); await photo('accueil');
  await appuyer('.age[data-age="' + lot + '"]', 'accueil');
  await page.waitForFunction(() => __globe.etat().ecran === 'jeu');
  const total = await page.evaluate(a => __essai.nMissions(a), age);
  let cacheMax = 0, garde = 0, dernierPas = '';

  for (let tour = 0; tour < 400; tour++) {
    const e = await etat();
    if (e.ecran === 'final') break;
    if (e.ecran !== 'jeu') { noter('écran inattendu : ' + e.ecran); break; }
    const ou = age + ' ans ' + nomTaille + ' mission ' + (e.iMission + 1) + ' étape ' + (e.iEtape + 1);
    if (await visible('#tampon')) {
      await pause(700); await verifier(ou + ' (tampon)'); await photo('m' + (e.iMission + 1) + '-tampon');
      const g = await page.evaluate(a => { const s = JSON.parse(localStorage.getItem('jeu-3d-globe') || '{}'), c = JSON.parse(localStorage.getItem('cartes-album-' + (a === 9 ? 'essai1' : a)) || '{}'); return { fait: Object.keys((s.fait || {})[a] || {}).length, paquets: c.paquets || 0, lien: !document.getElementById('tPaquet').hidden, href: document.getElementById('tLien').getAttribute('href') }; }, age);
      garde++;
      if (g.fait !== garde) noter(ou + ' : progression gardée ' + g.fait + ' au lieu de ' + garde);
      if (g.paquets !== garde) noter(ou + ' : ' + g.paquets + ' paquets de cartes au lieu de ' + garde);
      if (!g.lien || !(age === 9 ? /cartes\/index\.html$/ : /cartes\/index\.html\?age=/).test(g.href))      // avec un joueur, l'album est le sien : pas d'âge dans l'adresse
        noter(ou + ' : lien vers le paquet absent (' + g.href + ')');
      console.log('  mission ' + (e.iMission + 1) + ' réussie (' + Math.round((Date.now() - debut) / 1000) + ' s)');
      await appuyer('#tSuite', ou); await pause(600); continue;
    }
    if (await visible('#quiz')) {
      await page.waitForFunction(() => __globe.monde.vue.leve === 1, null, { timeout: 8000 }).catch(() => {});
      const et = await page.evaluate(() => __essai.etape());
      await verifier(ou + ' (question)'); await photo('m' + (e.iMission + 1) + 'e' + (e.iEtape + 1) + '-question');
      const c = await page.evaluate(() => __essai.cache()); if (c.part > 0.6) noter(ou + ' : la question cache ' + Math.round(c.part * 100) + ' % du globe');
      if (expres) {
        const iFaux = et.choix.findIndex(x => !x.ok);
        await appuyer('#qChoix button:nth-child(' + (iFaux + 1) + ')', ou); await pause(400);
        const a = (await page.evaluate(() => { const q = document.getElementById('qAide'); return q.hidden ? '' : q.textContent; })).replace(/[\u00a0\u202f]/g, ' ');
        if (a !== et.choix[iFaux].aide) noter(ou + ' : l’aide de la mauvaise réponse ne s’affiche pas');
        await verifier(ou + ' (question, aide)'); await photo('m' + (e.iMission + 1) + 'e' + (e.iEtape + 1) + '-question-aide');
      }
      await appuyer('#qChoix button:nth-child(' + (et.choix.findIndex(x => x.ok) + 1) + ')', ou); await pause(500);
      await verifier(ou + ' (question, bravo)'); await photo('m' + (e.iMission + 1) + 'e' + (e.iEtape + 1) + '-question-bravo');
      await appuyer('#qSuite', ou);
      await page.waitForFunction(([m, i]) => { const s = __globe.etat(); return s.iMission !== m || s.iEtape !== i || !document.getElementById('tampon').hidden; }, [e.iMission, e.iEtape], { timeout: 20000 }).catch(() => noter(ou + ' : rien ne se passe après la question'));
      continue;
    }
    if (await visible('#bSuite')) {
      await pause(300); await verifier(ou + ' (bravo)'); await photo('m' + (e.iMission + 1) + 'e' + (e.iEtape + 1) + '-bravo');
      await appuyer('#bSuite', ou); await pause(500); continue;
    }
    if (e.bloque) { await pause(300); continue; }
    const et = await page.evaluate(() => __essai.etape());
    const pas = e.iMission + '.' + e.iEtape;
    if (pas !== dernierPas) {
      dernierPas = pas; await repos(); await pause(500);
      await verifier(ou); await photo('m' + (e.iMission + 1) + 'e' + (e.iEtape + 1));
      const c = await page.evaluate(() => __essai.cache()); cacheMax = Math.max(cacheMax, c.part);
      if (c.part > 0.25) noter(ou + ' : l’interface cache ' + Math.round(c.part * 100) + ' % du globe');
      const txt = (await page.evaluate(() => document.getElementById('mTexte').textContent)).replace(/[\u00a0\u202f]/g, ' ');
      if (txt !== et.texte) noter(ou + ' : consigne affichée « ' + txt + ' » au lieu de « ' + et.texte + ' »');
    }
    if (et.type === 'saison') {
      await appuyer('#saisons button[data-saison="' + et.vers + '"]', ou);
      await page.waitForFunction(() => !document.getElementById('bSuite').hidden && !document.getElementById('bulle').hidden, null, { timeout: 15000 }).catch(() => noter(ou + ' : le mois choisi ne donne rien'));
      continue;
    }
    if (et.type === 'tourne' && et.heure != null) {      // amener la ville à la bonne heure, l'horloge sous les yeux
      const m = await page.evaluate(() => ({ az: __globe.monde.azimut, lat: __globe.monde.vue.lat })); await tourner(m.lat, et.lieu[1] - m.az - (et.heure - 12) * 15);
      await page.waitForFunction(() => !document.getElementById('bSuite').hidden, null, { timeout: 20000 }).catch(() => noter(ou + ' : la bonne heure n’est pas reconnue'));
      continue;
    }
    if (et.type === 'tourne') {
      for (let k = 0; k < 12 && !(await etat()).bloque; k++) {
        const d = await page.evaluate(() => __essai.depart());
        await doigts.poser([[d.x, d.y]]); for (let i = 1; i <= 8; i++) { await pause(18); await doigts.bouger([[d.x + (et.nuit ? -12 : 12) * i, d.y]]); } await pause(160); await doigts.lever();
        await pause(1300);
      }
      if (!(await etat()).bloque) noter(ou + ' : faire tourner le globe ne fait pas ' + (et.nuit ? 'tomber la nuit' : 'lever le jour') + '');
      await page.waitForFunction(() => !document.getElementById('bSuite').hidden || !document.getElementById('tampon').hidden, null, { timeout: 20000 }).catch(() => noter(ou + ' : pas de suite après avoir fait tourner le globe'));
      continue;
    }
    // une étape « touche »
    if (expres) {
      const f = await page.evaluate(() => __essai.viser(true));
      if (f) {
        await doigts.toucher(f.x, f.y); await pause(700);
        const b = (await page.evaluate(() => { const x = document.getElementById('bulle'); return x.hidden ? '' : document.getElementById('bTexte').textContent; })).replace(/[\u00a0\u202f]/g, ' ');
        if (!b) noter(ou + ' : une erreur ne dit rien');
        else if (age === 9 && !/^Là, c’est \d+°.*, \d+°/.test(b)) noter(ou + ' : l’erreur ne dit pas les coordonnées (« ' + b + ' »)');
        else if (age !== 4 && !b.includes(et.aide)) noter(ou + ' : l’erreur ne donne pas l’indice (« ' + b + ' »)');
        await verifier(ou + ' (erreur)'); await photo('m' + (e.iMission + 1) + 'e' + (e.iEtape + 1) + '-erreur');
        if ((await etat()).bloque) { noter(ou + ' : une mauvaise réponse a été comptée bonne'); continue; }
        await repos(); await pause(1800); await repos();          // à 4 ans, le globe se tourne tout seul vers la réponse
      }
    }
    let p = await page.evaluate(() => __essai.viser(false));
    if (!p || p.large < 20) {
      const ind = await page.evaluate(() => __essai.indice());
      if (ind) await tourner(ind[0], ind[1]);
      await pause(300);
      p = await page.evaluate(() => __essai.viser(false));
    }
    if (!p) { noter(ou + ' : la réponse reste introuvable ou cachée par l’interface'); await photo('introuvable'); break; }
    if (p.large < (age === 4 ? 40 : 24)) console.log('  (cible étroite : ' + p.large + ' points — ' + et.texte + ')');
    await doigts.toucher(p.x, p.y, { tremble: 2 });
    const ok = await page.waitForFunction(() => __globe.etat().bloque, null, { timeout: 4000 }).then(() => true, () => false);
    if (!ok) { noter(ou + ' : la bonne réponse (' + Math.round(p.x) + ', ' + Math.round(p.y) + ') est refusée — ' + et.texte); await photo('refuse'); if (++tour > 380) break; await pause(1500); continue; }
    await page.waitForFunction(() => !document.getElementById('bSuite').hidden || !document.getElementById('tampon').hidden, null, { timeout: 25000 }).catch(() => noter(ou + ' : pas de suite après la bonne réponse'));
  }

  const fin = await etat();
  if (fin.ecran !== 'final') noter(age + ' ans ' + nomTaille + ' : la fin n’est pas atteinte (mission ' + (fin.iMission + 1) + ', étape ' + (fin.iEtape + 1) + ')');
  else {
    await pause(800); await verifier('fin'); await photo('fin');
    if (garde !== total) noter('fin : ' + garde + ' tampons au lieu de ' + total);
    // rejouer la première mission ne doit pas redonner de paquet
    await appuyer('#explorer', 'fin'); await pause(800);
    const d = await page.evaluate(() => __essai.depart()); await doigts.toucher(d.x, d.y); await pause(500);
    if (!(await visible('#bulle'))) noter('exploration libre : toucher le globe ne dit rien');
    await verifier('exploration libre'); await photo('libre');
    const pq = await page.evaluate(a => (JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}').paquets || 0), age === 9 ? 'essai1' : age);
    if (pq !== total) noter('fin : ' + pq + ' paquets au lieu de ' + total);
  }
  soucis.forEach(s => noter(s));
  console.log((defauts.length ? 'ÉCHEC' : 'RÉUSSI') + ' — ' + age + ' ans, ' + nomTaille + (expres ? ', avec erreurs exprès' : '') + ' : ' + garde + '/' + total + ' missions, ' + defauts.length + ' défaut(s), globe caché au pire à ' + Math.round(cacheMax * 100) + ' %, ' + Math.round((Date.now() - debut) / 1000) + ' s');
  await nav.close();
  process.exit(defauts.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(2); });
