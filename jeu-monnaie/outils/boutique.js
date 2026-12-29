// node jeu-monnaie/outils/boutique.js LxH [DOSSIER|-] [niveaux : 1,2,3] [morceaux : abcd] : joue toute la petite boutique avec de vrais touchers et de vrais glissers, et se trompe exprès partout où l'on peut.
// Un joueur par niveau (5, 8 et 11 ans). Contrôle les comptes affichés (refaits ici), les cibles (44 px, 60 pour les plus jeunes), les débordements, les points (une fois, jamais deux), les pièces mal rendues, un prix trop haut, la mémoire abîmée. Le robot sert lui-même les fichiers.
'use strict';
const { chromium } = require('playwright'), http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..');
const [W, H] = (process.argv[2] || '390x844').split('x').map(Number), DOS = process.argv[3] && process.argv[3] !== '-' ? process.argv[3] : '', NIVS = (process.argv[4] || '1,2,3').split(',').map(Number), MORCEAUX = process.argv[5] || 'abcd';      // a : la journée et son histoire ; b : les prix comparés ; d : les citrons comparés, les calculs, le bocal ; c : la carte, les points, les histoires, les décors
const LIMITES = { 1: [2, 3, 1, 2, 3, 2], 2: [2, 3, 1, 2, 4, 2, 3, 1, 2, 3], 3: [1.5, 2, 1.2, 1.5, .5, 2.5, 1.5, 1, 2, 1.2, 1.5, .8, 1.5, 2, 1.2, 1, 2.5, 1.5, 1.2, 2] };
const T = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.webp': 'image/webp', '.jpg': 'image/jpeg', '.png': 'image/png', '.woff2': 'font/woff2', '.json': 'application/json', '.svg': 'image/svg+xml' };
const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[path.extname(f)] || 'application/octet-stream' }); r.end(e ? '' : b); }); });
const soucis = new Set(), dit = (v, t) => { if (!v) soucis.add(t); return v; }; let faits = 0;
const cents = t => { const m = /(−)?(\d+)(?:,(\d\d))?/.exec(t); return (m[1] ? -1 : 1) * (+m[2] * 100 + +(m[3] || 0)); };
function regarder(min) {
  const r = [], vu = e => { const z = e.getBoundingClientRect(); return z.width > 0 && z.height > 0 && getComputedStyle(e).visibility !== 'hidden'; };
  const defile = e => { for (let p = e.parentElement; p && p !== document.body; p = p.parentElement) if (/auto|scroll/.test(getComputedStyle(p).overflowY) && p.scrollHeight > p.clientHeight + 1) return true; return false; };
  if (document.documentElement.scrollWidth > innerWidth + 1) r.push('trop large');
  document.querySelectorAll('button, a, #dit, #titre, .ruse, .retiens, .bandeau span, .plus2, .recette').forEach(e => { if (!vu(e) || e.closest('.vol, .fantome, #qui-joue') || e.id === 'qui-joue') return; const z = e.getBoundingClientRect(), t = (e.textContent || e.id).trim().slice(0, 28);
    if (z.left < -1 || z.right > innerWidth + 1) r.push('hors en largeur : ' + t); if ((z.bottom > innerHeight + 1 || z.top < -1) && !defile(e)) r.push('hors en hauteur : ' + t + ' ' + Math.round(z.bottom)); if (e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).display !== 'inline') r.push('texte coupé : ' + t);
    if (/^(BUTTON|A)$/.test(e.tagName) && (z.width < min - 0.6 || z.height < min - 0.6)) r.push('cible petite : ' + t + ' ' + Math.round(z.width) + 'x' + Math.round(z.height)); });
  const sc = document.getElementById('scene'), z = sc.getBoundingClientRect(); if (z.width && z.height < Math.min(130, innerHeight * .2)) r.push('scène trop petite : ' + Math.round(z.height));
  sc.querySelectorAll('.stand text, .bocal text, .part b, .fois2').forEach(e => { const q = e.getBoundingClientRect(); if (q.width && (q.left < z.left - 1 || q.right > z.right + 1)) r.push('texte hors du dessin : ' + e.textContent.slice(0, 20)); });
  if (/undefined|NaN|Infinity|\[object/.test(document.body.innerHTML)) r.push('texte cassé'); return r;
}
async function partie(b, niv, mc) {
  const ctx = await b.newContext({ viewport: { width: W, height: H }, hasTouch: true, deviceScaleFactor: 1 }), p = await ctx.newPage(), N = 'n' + niv + mc, L = LIMITES[niv].map(x => Math.round(x * 100)), min = niv === 1 ? 60 : 44; let photoN = 0; p.setDefaultTimeout(15000);
  p.on('pageerror', e => soucis.add(N + ' erreur : ' + e.message)); p.on('response', r => { if (r.status() >= 400) soucis.add('fichier manquant : ' + r.url()); });
  await p.addInitScript(() => { window.__dits = []; const s = { cancel() { }, speak(u) { __dits.push(u.text); }, getVoices() { return []; }, addEventListener() { } }; Object.defineProperty(window, 'speechSynthesis', { value: s, configurable: true }); });
  const E = () => p.evaluate(() => { const e = PageBoutique.etat(), x = e.x || {}; return { ph: x.ph, id: x.id, r: x.q ? x.q.r : null, choix: x.q ? x.q.choix : null, bande: x.q ? x.q.bande : 0, j: x.j || null, prix: x.prix, donne: x.donne, essais: x.essais, file: x.file, part: x.part, neuve: x.neuve, fait: e.fait, ecran: e.ecran, stock: e.S && e.S.stock }; });
  const photo = async n => { if (DOS) await p.screenshot({ path: `${DOS}/${W}-${N}-${String(photoN++).padStart(2, '0')}-${n}.png` }); };
  const mesure = async (n, cliche) => { faits++; await p.waitForTimeout(cliche ? 380 : 60); (await p.evaluate(regarder, min)).forEach(x => soucis.add(`${W}x${H} ${N} ${n} : ${x}`)); if (cliche) await photo(n); };
  const tape = async s => { const l = p.locator(s).first(); await l.waitFor({ state: 'visible' }); await p.waitForTimeout(40); await l.tap(); };
  const calme = () => p.waitForTimeout(400);
  const glisse = async (s, vers) => { const a = await p.locator(s).first().boundingBox(), z = await p.locator(vers).first().boundingBox(); await p.mouse.move(a.x + a.width / 2, a.y + a.height / 2); await p.mouse.down(); await p.mouse.move(a.x + a.width / 2, a.y - 20, { steps: 3 }); await p.mouse.move(z.x + z.width / 2, z.y + z.height / 2, { steps: 5 }); await p.mouse.up(); await p.waitForTimeout(370); };
  const phase = (...l) => p.waitForFunction(l => { const x = PageBoutique.etat().x; return x && l.includes(x.ph); }, l, { timeout: 25000 });
  const points = () => p.evaluate(() => { const c = Joueurs.compte(Joueurs.actif().id); return c.solde; });
  const pave = async v => { for (const c of String(Math.floor(v / 100)) + (v % 100 ? ',' + String(v % 100).padStart(2, '0') : '')) await tape(`.pave [data-k="${c}"]`); await tape('.pave [data-k="ok"]'); };
  // répondre à la question affichée, d'abord de travers
  const repondre = async (nom, vrai) => {
    await p.waitForFunction(() => { const x = PageBoutique.etat().x; return x && x.ph === 'question' && x.q; }); const e = await E(); if (vrai != null) dit(e.r === vrai, `${N} ${nom} : le jeu attend ${e.r}, le compte refait donne ${vrai}`); await calme(); await mesure(nom, true);
    if (e.choix) { const f = e.choix.find(c => c !== e.r); await tape(`.choix3 [data-r="${f}"]`); await p.waitForTimeout(80); dit((await E()).r === e.r, nom + ' : erreur acceptée'); await tape(`.choix3 [data-r="${e.r}"]`); }
    else if (e.bande) { const v = e.r / 100; await tape(`.num2[data-n="${v % 10 + 1}"]`); await p.waitForTimeout(80); dit((await E()).r === e.r, nom + ' : erreur acceptée'); await tape(`.num2[data-n="${v}"]`); }
    else { await pave(e.r + (niv === 3 ? 10 : 100)); await p.waitForTimeout(80); dit((await E()).r === e.r, nom + ' : erreur acceptée'); await mesure(nom + '-faux'); await pave(e.r); }
    await p.waitForFunction(r => { const x = PageBoutique.etat().x; return !x || !x.q || x.q.r !== r || x.ph !== 'question'; }, e.r);
  };
  const fin = async (id, neuve) => { await phase('fin'); await calme(); const e = await E(); dit(e.neuve === neuve, `${N} ${id} : neuve ${e.neuve}`); await mesure(id + '-fin', true); };
  try {
    await p.goto(U + 'joueurs/'); await p.evaluate(a => { Joueurs.choisir(Joueurs.creer({ nom: 'Essai', perso: 'panda', couleur: Joueurs.COULEURS[3], age: String(a) }).id); }, [0, 5, 8, 11][niv]);
    await p.goto(U + 'jeu-monnaie/'); await p.waitForTimeout(500); await p.locator('#versBoutique').tap(); await p.waitForFunction(() => window.PageBoutique); await mesure('accueil', true); dit(await p.locator(`.niveau[aria-pressed="true"]`).getAttribute('data-niv') === String(niv), N + ' : le niveau suit le joueur');
    for (let i = 0; i < 3; i++) await p.locator('#accueil .part').nth(i).tap(); dit((await p.evaluate(() => document.getElementById('dit').textContent)).includes('bénéfice'), 'l’ensemble se dit');

    if (mc === 'a') {
    /* 1. la journée : d'abord un prix fou, puis le bon ; un verre glissé, un verre touché ; la monnaie fausse, puis juste */
    await p.waitForTimeout(350); await tape('.tuile[data-id="jour"]'); await phase('achat'); await calme(); await mesure('achat', true);
    const but = [0, 6, 8, 12][niv], gros = [0, 0, 5, 5][niv]; let c = 0; await glisse('.piece[data-n="1"]', '#scene'); c++; dit((await E()).stock === 1, N + ' : un citron glissé'); while (gros && c + gros <= but) { await tape(`.piece[data-n="${gros}"]`); c += gros; } while (c < but) { await tape('.piece[data-n="1"]'); c++; } await tape('.moins'); await tape('.piece[data-n="1"]'); await p.waitForTimeout(480); dit((await E()).stock === but, N + ' : ' + but + ' citrons'); await mesure('achat-plein');
    await tape('#ok'); await calme(); await mesure('prix', true); const cher = [0, 500, 500, 300][niv], prix = [0, 200, 300, 120][niv]; await tape(`.etiq[data-p="${cher}"]`); await tape('#ok'); await p.waitForTimeout(1500); await photo('trop-cher'); await phase('soir'); await calme(); await mesure('personne', true); dit(/Personne/.test(await p.evaluate(() => document.getElementById('dit').textContent)), N + ' : personne n’achète'); await tape('.fort'); await phase('prix'); await calme(); dit(await p.locator(`.etiq[data-p="${cher}"]`).isDisabled(), N + ' : le prix déjà vu est barré'); await tape(`.etiq[data-p="${prix}"]`); await tape('#ok');
    let v = 0, rendu = 0; for (;;) {
      await phase('servir', 'payer', 'rendre', 'soir', 'compter', 'question', 'garder'); let e = await E(); if (e.ph === 'servir') { await p.waitForSelector('#verre'); if (!v) await mesure('servir', true); if (v % 2) await tape('#verre'); else await glisse('#verre', '#scene'); v++; await phase('payer', 'rendre'); e = await E(); }
      if (e.ph === 'payer') { await p.waitForSelector('#argent'); if (v === 1) await mesure('payer'); await tape('#argent'); await p.waitForFunction(() => PageBoutique.etat().x.ph !== 'payer' || !document.querySelector('#argent')); await p.waitForTimeout(100); await p.evaluate(() => { const x = PageBoutique.etat().x; if (x.ph === 'payer') x.ph = 'attente'; }); }
      else if (e.ph === 'rendre') { const du = e.donne - e.prix, P = (await p.$$eval('.tiroir [data-v]', l => l.map(b => +b.dataset.v))).sort((a, b) => b - a); await calme(); await mesure('rendre', !rendu);
        if (!rendu++) { await glisse('.tiroir [data-v]', '.plateau2'); if (P[P.length - 1] === du) await tape('.tiroir [data-v]'); await tape('#ok'); await p.waitForTimeout(150); dit((await E()).ph === 'rendre' && /ajoute|trop/.test(await p.evaluate(() => document.getElementById('dit').textContent)), N + ' : mauvaise monnaie expliquée'); await calme(); await mesure('rendre-faux', true); while (await p.locator('.plateau2 .sou2').count()) await tape('.plateau2 .sou2'); }
        let r = du; for (const q of P) while (r >= q) { await tape(`.tiroir [data-v="${q}"]`); r -= q; } dit(r === 0, 'monnaie'); await mesure('rendre-juste'); await tape('#ok'); await p.evaluate(() => { const x = PageBoutique.etat().x; if (x.ph === 'rendre') x.ph = 'attente'; }); }
      else break; }
    const vendus = Math.min(but, L.filter(x => x >= prix).length), entre = vendus * prix, sort = [0, but * 100, but * 100 + 200, but * 60 + 300][niv], reste = entre - sort;
    if (niv === 1) { await phase('compter'); await calme(); await mesure('compter', true); for (let i = 0; i < sort / 100; i++) if (i % 2) await tape('.tas .sou2'); else await glisse('.tas .sou2', '.bourse2'); await p.waitForSelector('.num2'); await mesure('compter-reste', true); await tape('.num2[data-n="10"]'); await tape(`.num2[data-n="${reste / 100}"]`); }
    else { await phase('question'); await repondre('entre', entre); if (niv === 3) await repondre('a-peu-pres'); await repondre('reste', Math.abs(reste)); }
    if (reste > 0) { await phase('garder'); await calme(); await mesure('garder', true); if (niv === 1) { await glisse('.tas .sou2', '.bourse2'); await tape('.tas .sou2'); await tape('#ok'); } else if (niv === 2) { await tape('.reglette .b:last-child'); await tape('#ok'); } else { await tape('.choix3 [data-t="20"]'); await repondre('part', reste / 5); } }
    await fin('jour', true); const j = (await E()).j; dit(j.entre === entre && j.sort === sort && j.reste === reste, `${N} : la journée refaite ${entre}-${sort} contre ${j.entre}-${j.sort}`);
    dit((await p.locator('#scene .part b').allTextContents()).map(cents).join() === [entre, sort, reste].join(), N + ' : l’ensemble montre la vraie journée'); await p.waitForTimeout(2500); const pt = await points(); dit(pt > 0, N + ' : des points');

    /* l'histoire : une mauvaise réponse, puis la suite */
    await tape('.choix2 .fort'); await calme(); await mesure('histoire', true); await tape('.choix1 [data-bon="0"]'); await calme(); await mesure('histoire-reponse', true);

    } if (mc === 'b' || mc === 'd') {
    /* 2. et 3. : trois jours, un pari, la mauvaise colonne, la bonne */
    for (const id of [mc === 'b' ? 'prix' : 'citrons']) {
      await p.evaluate(i => PageBoutique.ouvrir(i), id); await calme(); const O = await p.$$eval('.etiq', l => l.map(b => +b.dataset.p)), ordre = [O[1], O[O.length - 1], O[0]];
      for (let k = 0; k < 3; k++) { await phase('choisir'); await calme(); if (!k) await mesure(id, true); await tape(`.etiq[data-p="${ordre[k]}"]`); await tape('#ok'); if (k) { await phase('pari'); await calme(); if (k === 1) await mesure(id + '-pari', true); await tape('.choix3 .b:last-child'); } await phase('courir'); if (k === 1) await p.waitForTimeout(1600); if (k) { if (k === 1) await mesure(id + '-court', true); await calme(); const s = p.locator('#outils .b', { hasText: 'Voir le soir' }); if (await s.count()) await s.tap().catch(() => { }); } await phase('tableau'); await calme(); await p.waitForTimeout(500); await mesure(id + '-tableau' + (k + 1), k === 2 || !k); if (k < 2) await tape('#encore'); }
      const e = await E(), haut = Math.max(...e.essais.map(q => q.reste)), bons = e.essais.map(q => q.reste === haut); e.essais.forEach(q => { const w = L.filter(z => z >= q.prix).length, a = Math.min(w, q.citrons); dit(q.reste === a * q.prix - q.citrons * (niv === 3 ? 60 : 100) - [0, 0, 200, 300][niv], `${N} ${id} : jour ${q.prix}/${q.citrons}`); });
      await tape(`.colj[data-i="${bons.indexOf(false)}"]`); await p.waitForTimeout(100); dit((await E()).ph === 'tableau', id + ' : mauvaise colonne refusée'); await tape(`.colj[data-i="${bons.indexOf(true)}"]`); await fin(id, true);
    }

    } if (mc === 'd') {
    /* 4. calculer malin */
    await tape('.choix2 .b:last-child'); await calme(); for (let k = 0; k < 4; k++) { await phase('question'); if (k === 1) { await calme(); await tape('.pouce'); } await repondre('malin' + k); await phase('malin-oui'); await calme(); await mesure('malin' + k + '-oui', true); if (await p.locator('.choix2').count()) { await tape('.choix2 .b:last-child'); await p.waitForTimeout(150); } await tape('#outils > .fort'); } await fin('malin', true);

    /* 5. mettre de côté */
    await tape('.choix2 .b:last-child'); await phase('part'); await calme(); await mesure('but', true); await p.locator('.etiq').nth(1).tap(); if (niv === 3) await repondre('but-part', 160); await phase('jours'); await calme(); await tape('.reglette .b:last-child'); await mesure('but-jours', true); await tape('#ok'); await p.waitForTimeout(900); await photo('but-file'); await phase('pluie'); await calme(); await mesure('but-pluie', true); await tape('.choix2 [data-bon="0"]'); await p.waitForTimeout(100); dit((await E()).ph === 'pluie', 'pluie : erreur refusée'); await tape('.choix2 [data-bon="1"]'); await fin('but', true);

    } if (mc === 'c') {
    /* 6. la carte : chaque carte d'abord dans une mauvaise case */
    await p.waitForTimeout(350); await tape('.tuile[data-id="carte"]'); await phase('signes'); await calme(); await mesure('carte', true);
    for (let tour = 0; tour < 12; tour++) { const e = await E(); if (e.ph === 'fin') break; const q = e.file[0], z = e.ph === 'signes' ? q : { e: 'entre', s: 'sort', r: 'reste' }[q[2]], f = ['entre', 'sort', 'reste'].find(a => a !== z); if (tour % 2) await glisse('#acarte', `.boite2[data-z="${f}"]`); else await tape(`.boite2[data-z="${f}"]`); await p.waitForTimeout(60); dit((await E()).file.length === e.file.length, 'carte : mauvaise case acceptée'); if (tour === 4) await mesure('carte-milieu', true); if (tour % 2) await tape(`.boite2[data-z="${z}"]`); else await glisse('#acarte', `.boite2[data-z="${z}"]`); await p.waitForTimeout(120); }
    await fin('carte', true); await p.waitForTimeout(6500);

    /* les points : rien de plus en refaisant, ni en passant à plus facile */
    const avant = await points(); await p.evaluate(() => PageBoutique.ouvrir('carte')); for (let t = 0; t < 12; t++) { const e = await E(); if (e.ph === 'fin') break; const q = e.file[0]; await tape(`.boite2[data-z="${e.ph === 'signes' ? q : { e: 'entre', s: 'sort', r: 'reste' }[q[2]]}"]`); await p.waitForTimeout(60); } await fin('refaite', false); await p.waitForTimeout(2500); dit(await points() === avant, `${N} : refaire donne des points (${avant} puis ${await points()})`);
    const f = (await E()).fait; for (let n = 1; n <= 3; n++) dit(Object.keys(f[n]).length === (n <= niv ? 1 : 0), `${N} : niveau ${n}, ${Object.keys(f[n]).length} réussies`);

    /* les onze histoires, la maison, l'accueil plein */
    await tape('#maison'); await calme(); await mesure('accueil-plein', true); await p.locator('.large').first().tap(); await calme(); await mesure('histoires', true); const ids = await p.$$eval('.tuile', l => l.map(b => b.dataset.id)); dit(ids.length === 11, 'onze histoires');
    for (const i of ids) { await p.evaluate(i => PageBoutique.histoire(i), i); await calme(); await mesure('h-' + i, niv === 2); await tape('.choix1 [data-bon="1"]'); await calme(); await mesure('h-' + i + '-r', niv !== 1); }
    await p.evaluate(() => PageBoutique.accueil()); await calme(); await p.locator('.large').last().tap(); await calme(); await mesure('maison', true); const muets = await p.evaluate(() => window.Langues && Langues.langue !== 'fr' ? [] : __dits.filter(t => /[€%×=]|undefined|<|\d,\d\d\b/.test(t))); dit(!muets.length, N + ' : mal lu : ' + muets.slice(0, 3).join(' | '));
    /* mémoire abîmée */
    await p.evaluate(() => { localStorage.setItem('jeu-monnaie-boutique', '{"fait":['); localStorage.setItem('jeu-monnaie-journal', '[4'); }); await p.goto(U + 'jeu-monnaie/boutique.html'); await p.waitForFunction(() => window.PageBoutique); dit(!Object.keys((await E()).fait[1]).length, 'mémoire abîmée');
    /* les trois décors */
    for (const t of [1, 2]) { await p.evaluate(t => Joueurs.decor(Joueurs.actif().id, t), t); await p.goto(U + 'jeu-monnaie/boutique.html?t' + t); await p.waitForTimeout(700); dit(await p.evaluate(() => document.documentElement.getAttribute('data-ton')) === '1', 'décor ' + t); await mesure('decor' + t, true); await tape('.tuile[data-id="prix"]'); await calme(); await mesure('decor' + t + '-stand', true); } }
  } catch (e) { soucis.add(`${N} PANNE ${e.message.split('\n').slice(0, 3).join(' ')} ${(/boutique\.js:(\d+:\d+)\)?\s*$/m.exec(e.stack) || [])[1] || ''} ${JSON.stringify(await E().then(x => [x.id, x.ph, x.r]).catch(() => ''))}`); await photo('panne').catch(() => { }); }
  await ctx.close();
}
let U; srv.listen(0, async () => { U = 'http://localhost:' + srv.address().port + '/'; if (DOS) fs.mkdirSync(DOS, { recursive: true }); const b = await chromium.launch(); const file = NIVS.flatMap(n => [...MORCEAUX].map(m => [n, m])), un = async () => { for (let q; (q = file.shift());) await partie(b, ...q); }; await Promise.all([un(), un(), un()]); await b.close(); srv.close(); console.log(`${W}x${H} : ${faits} écrans regardés, ` + (soucis.size ? soucis.size + ' souci(s)\n  ' + [...soucis].slice(0, 40).join('\n  ') : 'tout va bien')); process.exit(soucis.size ? 1 : 0); });
