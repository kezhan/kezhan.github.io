// node jeu-tables/outils/malin.js [LxH] [âge] [DOSSIER] : un enfant fait les onze ruses de « Calculer malin », en se trompant, puis « Choisis ta ruse ».
// Contrôle : 4 400 tirages (chaque compte est refait), chaque écran (rien hors de l'écran, touches assez grandes, pas de défilement), les points, la mémoire abîmée. Serveur intégré.
'use strict';
const { chromium } = require('playwright'), http = require('http'), fs = require('fs'), path = require('path'), R = require('../ruses.js'), RAC = path.join(__dirname, '../..');
const [W, H] = (process.argv[2] || '390x844').split('x').map(Number), AGE = process.argv[3] || '9', DOS = process.argv[4] || '', soucis = new Set(); let n = 0;
const il = (ok, t) => { n++; if (!ok) soucis.add(t); };
const vaut = t => { t = String(t).replace(/−/g, '-').replace(/×/g, '*'); let m; if ((m = t.match(/^La moitié de (\d+)$/))) return m[1] / 2; if ((m = t.match(/^De (\d+) à (\d+)$/))) return m[2] - m[1]; return /^[\d +*-]+$/.test(t) ? Function('return ' + t)() : NaN; };
for (const x of R.liste) {
  il(x.regle && x.type && x.recul.r.length === 3 && x.recul.dit.length > 60 && x.recul.dit.length < 330, x.id + ' : fiche');
  for (const N of [6, 8, 9, 11]) for (let i = 0; i < 100; i++) {
    const y = x.tirer(N), ou = x.id + ' ' + y.ecrit;
    il(vaut(y.ecrit) === y.rep && y.rep > 0, ou + ' : réponse ' + y.rep); y.pas.forEach(p => il(vaut(p[0]) === p[1], ou + ' : pas ' + p)); il(y.pas[y.pas.length - 1][1] === y.rep, ou + ' : dernier pas');
    if (!y.trio) il(vaut(y.a + ' ' + y.o + ' ' + y.b) === y.rep, ou + ' : classé autrement'); il(new Set([y.court[0], y.long[0], y.faux[0]]).size === 3, ou + ' : chemins pareils');
    if (/^\d+ [+−] \d+$/.test(y.faux[0])) il(vaut(y.faux[0]) !== y.rep, ou + ' : le chemin faux est juste');
    const v = x.voir(y); il(v.length > 1 && !v[v.length - 1].q, ou + ' : voir'); v.forEach(e => { const im = typeof e.im === 'function' ? e.im() : e.im; il(!/NaN|undefined/.test(im.deco) && im.pts.every(p => p[0] > 2 && p[0] < 420 && p[1] > 2 && p[1] < 298), ou + ' : image'); if (e.q) il(e.q.some(q => q[1]) && new Set(e.q.map(q => String(q[0]))).size === e.q.length, ou + ' : choix ' + e.q.map(q => q[0])); });
  }
}
function regarder() {
  const r = [], h = document.documentElement; if (h.scrollWidth > innerWidth + 1) r.push('page trop large');
  document.querySelectorAll('button, a, #bulle, .calcul, .pas div, .regle, .reponse, .penser, .question, svg text').forEach(e => { const q = e.getBoundingClientRect(), t = (e.textContent || e.id).trim().slice(0, 28); if (!q.width) return; if (q.left < -1 || q.right > innerWidth + 1) r.push('dépasse : ' + t); if (['BUTTON', 'A'].includes(e.tagName) && Math.min(q.width, q.height) < 43) r.push('petite touche : ' + t); if (e.tagName !== 'text' && e.scrollWidth > e.clientWidth + 2) r.push('coupé : ' + t); });
  const c = document.querySelector('.cadre'); if (c) { const k = c.getBoundingClientRect(); c.querySelectorAll('text').forEach(e => { const q = e.getBoundingClientRect(); if (q.left < k.left - 1 || q.right > k.right + 1 || q.top < k.top - 1 || q.bottom > k.bottom + 1) r.push('sort du tableau : ' + e.textContent); }); const T = [...c.querySelectorAll('text')].map(e => [e.textContent, e.getBoundingClientRect()]); T.forEach((a, i) => T.slice(i + 1).forEach(b => { if (Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left) > 2 && Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top) > 12) r.push('se touchent : ' + a[0] + ' / ' + b[0]); })); }
  if (/undefined|NaN/.test(document.body.innerText)) r.push('texte cassé'); if (h.scrollHeight > innerHeight + 2 && (innerHeight > 600 || innerWidth > innerHeight || !['carte', 'recul', 'bilan'].includes(document.body.dataset.ecran))) r.push('il faut défiler de ' + (h.scrollHeight - innerHeight)); return r;
}
(async () => {
  const T = { html: 'text/html', js: 'text/javascript', css: 'text/css', svg: 'image/svg+xml', woff2: 'font/woff2' }, srv = http.createServer((q, r) => { let f = path.join(RAC, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, d) => { r.writeHead(e ? 404 : 200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(d); }); }); await new Promise(o => srv.listen(0, o)); const U = 'http://localhost:' + srv.address().port + '/';
  const b = await chromium.launch(), p = await (await b.newContext({ viewport: { width: W, height: H }, hasTouch: true, reducedMotion: 'reduce' })).newPage(); p.setDefaultTimeout(9000); p.on('pageerror', e => soucis.add('erreur : ' + e.message)); p.on('response', r => { if (r.url().startsWith(U) && r.status() > 399) soucis.add('absent : ' + r.url()); }); await p.route(u => !u.host.includes('localhost'), r => r.abort());
  const E = () => p.evaluate(() => Malin.etat()), bulle = () => p.textContent('#bulle'), mesure = async ou => { await p.waitForTimeout(60); for (const s of await p.evaluate(regarder)) il(0, ou + ' : ' + s); n++; if (DOS) await p.screenshot({ path: DOS + '/malin-' + W + '-' + ou + '.png' }); };
  const taper = async v => { for (const c of String(v)) await p.click('.pave [data-t="' + c + '"]'); await p.click('.pave .ok'); }, bon = '#page [data-bon="1"]', non = '#page [data-bon="0"]';
  const resoudre = async () => { const c = await p.textContent('.calcul'); for (let k = 0; k < 6; k++) { await taper((await E()).but); if (await p.locator('.calcul.oui').count()) break; } await p.waitForFunction(c => !document.querySelector('.calcul.oui') || document.querySelector('.calcul').textContent !== c && !document.querySelector('.calcul.oui'), c); };
  const mesureLien = async () => { await p.waitForTimeout(300); if (DOS) await p.screenshot({ path: DOS + '/malin-' + W + '-lien.png' }); };
  try {
    await p.goto(U + 'joueurs/'); await p.evaluate(a => { Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: a }).id); localStorage.setItem('tables-progres-malin', '{"muet":true}'); }, AGE);
    await p.goto(U + 'jeu-tables/'); if (DOS) await p.screenshot({ path: DOS + '/malin-' + W + '-accueil.png' }); await p.waitForSelector('#versMalin', { state: 'visible' }); await mesureLien(); await p.click('#versMalin'); await p.waitForFunction(() => window.Malin); await mesure('00-carte'); await p.click('.milieu'); il((await E()).etape === 'carte' && (await bulle()).includes('trois ruses'), 'le milieu s’ouvre trop tôt');
    let k = 0; for (const x of R.liste) {
      k++; await p.click('[data-id="' + x.id + '"]'); let i = 0; while (await p.locator(bon).count()) { await mesure(x.id + '-1' + i++); if (await p.locator(non).count()) { const a = await bulle(); await p.locator(non).first().click(); il(await bulle() !== a, x.id + ' : erreur sans explication'); } await p.locator(bon).nth(x.id === 'couper' ? k % 3 : 0).click(); } await mesure(x.id + '-1' + i); await p.click('.gros');
      await mesure(x.id + '-2'); await p.click('[data-chemin="long"]'); await p.click('[data-chemin="faux"]'); await p.click('[data-chemin="court"]'); await mesure(x.id + '-2b'); await p.click('.gros');
      await mesure(x.id + '-3'); await resoudre(); await mesure(x.id + '-4'); await taper(9999); il(await p.locator('.pas .ici').count() === 1, x.id + ' : pas d’aide après l’erreur'); await mesure(x.id + '-4b'); await resoudre(); await resoudre();
      await p.waitForSelector('.recul'); await mesure(x.id + '-5'); await p.locator(non).first().click(); await p.click(bon); await mesure(x.id + '-6'); il((await p.locator('.penser').count()) === (+AGE >= 8 ? 1 : 0), x.id + ' : la façon de penser'); il((await E()).faits[x.id] === 1, x.id + ' : pas gardé'); await p.click('.petitgros');
    }
    await p.reload(); await p.waitForFunction(() => window.Malin); await mesure('01-carte-pleine'); await p.click('.milieu');
    for (let i = 0; i < 5; i++) { await mesure('02-melange' + i); if (await p.locator('[data-chemin="long"]').count()) await p.locator('[data-chemin="long"]').first().click(); await p.click('[data-chemin="court"]'); await resoudre(); } await mesure('03-bilan');
    il(await p.evaluate(() => Joueurs.compte(Joueurs.actif().id).solde) >= 0, 'compte'); await p.evaluate(() => localStorage.setItem('tables-progres-malin', '{"faits":[3,')); await p.reload(); await p.waitForFunction(() => window.Malin); il(!Object.keys((await E()).faits).length, 'mémoire abîmée');
  } catch (e) { soucis.add('PANNE ' + e.message.split('\n')[0]); if (DOS) await p.screenshot({ path: DOS + '/malin-panne.png' }); }
  await b.close(); srv.close(); console.log(W + 'x' + H + ', ' + AGE + ' ans : ' + n + ' contrôles, ' + soucis.size + ' échec(s)' + (soucis.size ? '\n  ' + [...soucis].slice(0, 40).join('\n  ') : '')); process.exit(soucis.size ? 1 : 0);
})();
