/* Académia : le son, les combats et les maisons, là où voix.js et petits-ecrans.js n'entrent pas. node outils-jeux/son-academia.js [LxH] [dossier d'images]
   Sans taille : 360x640, 667x375 et 1024x768 ensemble (une minute). Il vérifie, à 5 et à 9 ans :
   chaque écran (accueil, village, combat, maison, chaque lieu) a son bouton du son, touchable, qui ne couvre rien ; un combat et une question de maison
   se disent ; son coupé, plus rien ne se dit ni ne sonne, et cela tient après rechargement ; « Écouter » remet le son ; aucun bouton trop petit ni coupé. */
const { chromium } = require('playwright'), http = require('http'), fs = require('fs'), path = require('path'), racine = path.join(__dirname, '..');
const arg = process.argv.slice(2), tailles = (/^\d+x\d+$/.test(arg[0]) ? [arg.shift()] : ['360x640', '667x375', '1024x768']).map(t => t.split('x').map(Number)), dos = arg[0] || '';
const T = { html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json', png: 'image/png', webp: 'image/webp', svg: 'image/svg+xml', jpg: 'image/jpeg', mp3: 'audio/mpeg', woff2: 'font/woff2' };
let bons = 0, rates = 0; const ok = (v, m) => { if (v) bons++; else { rates++; console.log('  ÉCHEC ' + m); } };
function fausseVoix() {
  window.__dites = []; const S = { speaking: false, pending: false, paused: false, getVoices: () => [{ lang: 'fr-FR', name: 'essai' }], cancel() { S.speaking = false; }, resume() { }, pause() { },
    speak(u) { __dites.push(u.text); S.speaking = true; setTimeout(() => { S.speaking = false; if (u.onend) u.onend({}); }, 250); } };
  Object.defineProperty(window, 'speechSynthesis', { value: S, configurable: true }); window.SpeechSynthesisUtterance = function (t) { this.text = t; };
}
(async () => {
  const srv = http.createServer((q, r) => { let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; if (!f.startsWith(racine) || !fs.existsSync(f)) { r.writeHead(404); return r.end(); } r.writeHead(200, { 'Content-Type': T[f.split('.').pop()] || 'application/octet-stream' }); fs.createReadStream(f).pipe(r); });
  await new Promise(r => srv.listen(0, r)); const url = `http://localhost:${srv.address().port}/academia/`, nav = await chromium.launch();
  await Promise.all(tailles.map(async ([L, H], rang) => {
    const age = rang % 2 ? 5 : 9, cx = await nav.newContext({ viewport: { width: L, height: H }, hasTouch: true, serviceWorkers: 'block' }), t = n => `${L}x${H} ${n}`;
    await cx.addInitScript(() => { if (!localStorage.getItem('academia.vue')) localStorage.setItem('academia.vue', '2d'); }); await cx.addInitScript(fausseVoix);
    const p = await cx.newPage(); p.setDefaultTimeout(30000); p.on('pageerror', e => ok(false, t('erreur : ' + e.message)));
    const photo = n => dos ? p.screenshot({ path: path.join(dos, `son-${L}-${n}.png`) }) : null;
    // le bouton du son, et tous les boutons de l'écran
    const voir = async nom => {
      await photo(nom); const e = await p.evaluate(() => {
        const s = document.querySelector('.bouton-son'), R = x => x.getBoundingClientRect(), r = R(s), vu = b => b.checkVisibility({ opacityProperty: true, visibilityProperty: true }) && !b.closest('.cache') && R(b).width > 1;
        const dessus = document.elementFromPoint(r.x + r.width / 2, r.y + r.height / 2), l = [...document.querySelectorAll('button, a[href]')].filter(b => vu(b) && b !== s);
        const nom = b => (b.id || b.getAttribute('aria-label') || b.textContent.trim() || b.className).slice(0, 30), top = b => { const q = R(b), z = document.elementFromPoint(Math.min(innerWidth - 1, Math.max(0, q.x + q.width / 2)), Math.min(innerHeight - 1, Math.max(0, q.y + q.height / 2))); return z && (b === z || b.contains(z)); };
        const textes = [...document.querySelectorAll('h2, .pastille, .etat')].filter(vu);
        return { vu: vu(s), touche: !!dessus && s.contains(dessus), grand: r.width >= 44 && r.height >= 44 && r.x >= 0 && r.right <= innerWidth && r.y >= 0,
          couvre: l.filter(top).concat(textes).filter(b => { const q = R(b); return q.x < r.right - 1 && r.x < q.right - 1 && q.y < r.bottom - 1 && r.y < q.bottom - 1; }).map(nom),
          petits: l.filter(b => b.tagName === 'BUTTON' && top(b) && (R(b).width < 43.5 || R(b).height < 43.5)).map(b => nom(b) + ' ' + Math.round(R(b).width) + 'x' + Math.round(R(b).height)), coupes: l.filter(b => top(b) && (R(b).x < -1 || R(b).right > innerWidth + 1) || /reponse|lancer|g-plus/.test(b.className) && R(b).bottom > innerHeight + 1).map(nom) };
      });
      ok(e.vu && e.touche && e.grand, t(nom + ' : bouton du son ' + JSON.stringify([e.vu, e.touche, e.grand]))); ok(!e.couvre.length, t(nom + ' : le son couvre ' + e.couvre)); ok(!e.petits.length, t(nom + ' : trop petits : ' + e.petits)); ok(!e.coupes.length, t(nom + ' : coupés : ' + e.coupes));
    };
    const dites = () => p.evaluate(() => __dites.splice(0)), son = () => p.tap('.bouton-son'), etat = () => p.getAttribute('.bouton-son', 'aria-label');
    const combat = async (r = 'dojo') => { await p.evaluate(r => { document.getElementById('panneau').innerHTML = ''; entrerMonde(); setTimeout(() => commencerCombat(r), 900); }, r); await p.waitForFunction(() => ecranCourant === 'combat' && document.querySelector('#panneau button') && !document.getElementById('panneau').classList.contains('cache')); await p.waitForTimeout(900); };
    const maison = async () => { await p.evaluate(() => { P().lieu = 'maison_dojo'; sauver(); entrerMonde(); }); await p.waitForTimeout(1800); await voir('maison'); await dites(); await p.evaluate(() => { ouvrirPassage(passagesDe('dojo')[0], 'dojo'); }); await p.waitForSelector('#panneauPassage .ecouter'); await p.waitForTimeout(1500); };
    await p.goto(url); await p.waitForFunction(() => window.__jeuPret && window.__pret); await p.waitForTimeout(500); await voir('accueil');
    await p.evaluate(a => { const q = creerProfil('Léo', a); placer(q); ajouterCompagnon('plumix', 5); ajouterCompagnon('cavalin', 5); sauver(); entrerMonde(); }, age); await p.waitForTimeout(1800); await voir('village');
    // avec le son
    await dites(); await combat(); await voir('combat'); ok((await dites()).length, t('combat : rien ne se dit')); await p.tap('#panneau button'); await p.waitForSelector('#panneau .ecouter'); await p.waitForTimeout(1500); await voir('question'); ok((await dites()).length, t('question de combat : rien ne se dit'));
    for (const r of ['observatoire', 'albion', 'jardin', 'dojo']) { await combat(r); await p.tap('#panneau button'); await p.waitForSelector('#panneau .ecouter'); await p.waitForTimeout(700); await voir('question-' + r); }
    await maison(); await voir('passage'); ok((await dites()).length, t('question de maison : rien ne se dit'));
    // chaque lieu a le bouton dans son entête
    for (const id of await p.evaluate(() => [...document.querySelectorAll('.ecran')].filter(s => s.querySelector('.jardin-tete')).map(s => s.id))) {
      await p.evaluate(id => { taire(); montrer(id); }, id); const e = await p.evaluate(id => { const s = document.querySelector('.bouton-son'), r = s.getBoundingClientRect(), f = document.querySelector('#' + id + ' .jardin-tete .fermer').getBoundingClientRect(), l = [...document.querySelectorAll('#' + id + ' .jardin-tete > *')].filter(x => x.getBoundingClientRect().width).map(x => x.getBoundingClientRect()); return [!!s.closest('#' + id), r.right <= f.x && f.right <= innerWidth + 1, l.every((a, i) => l.every((b, j) => j <= i || a.right <= b.x + 1 || b.right <= a.x + 1 || a.bottom <= b.y + 1 || b.bottom <= a.y + 1))]; }, id);
      ok(e.every(Boolean), t('lieu ' + id + ' : entête ' + e)); await photo('lieu-' + id);
    }
    // sans le son
    await p.evaluate(() => { P().lieu = null; sauver(); }); await p.reload(); await p.waitForFunction(() => window.__jeuPret && window.__pret); await p.waitForTimeout(500); await son(); ok(await etat() === 'Remettre le son', t('le bouton ne coupe pas'));
    await p.reload(); await p.waitForFunction(() => window.__jeuPret && window.__pret); await p.waitForTimeout(500); ok(await etat() === 'Remettre le son', t('le silence est oublié au rechargement'));
    await p.evaluate(() => { choisirProfil(Object.keys(E.profils)[0]); window.__sons = 0; const A = window.AudioContext, o = AudioScheduledSourceNode.prototype.start; OscillatorNode.prototype.start = function () { __sons++; return o.apply(this, arguments); }; sfx.juste(); sfx.tap(); });
    ok(await p.evaluate(() => __sons === 0), t('un bruit malgré le silence')); await dites(); await combat(); await p.tap('#panneau button'); await p.waitForSelector('#panneau .ecouter'); await p.waitForTimeout(1500); let d = await dites(); ok(!d.length, t('son coupé, le combat dit : ' + d[0]));
    await maison(); d = await dites(); ok(!d.length, t('son coupé, la maison dit : ' + d[0]));
    await p.tap('#panneauPassage .ecouter'); await p.waitForTimeout(700); ok((await dites()).length && await etat() === 'Couper le son', t('« Écouter » ne remet pas le son'));
    await cx.close();
  }));
  console.log(`Son d’Académia : ${bons} contrôles, ${rates} échec(s).`); await nav.close(); srv.close(); process.exit(rates ? 1 : 0);
})().catch(e => { console.log('ÉCHEC du script', e.message); process.exit(1); });
