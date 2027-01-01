// node cahier/outils/jeux.js jeu-x … [--captures=FOLDER] [--ages=4,8,12] [--tailles=820x1180,1180x820,390x844,360x640] [--langues=fr,en] [--racine=COPY] : the games that follow the notebook, seen at three ages, four sizes, two languages.
// For each screen of the way below: the level of the style is the one of the age, the letters are those of the level, nothing is wider than the screen, no text cut in a button, no target under 44 px, no button covered.
// A game moved to the notebook adds its way here: selectors touched one after the other, « name=selector »; « selector! » is touched without a picture. --racine: another copy of the site, to see the page as it was before (no check of the style).
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright'), A = process.argv.slice(2), opt = (n, d) => (A.find(a => a.startsWith('--' + n + '=')) || '--x=' + d).split('=')[1], R = path.resolve(opt('racine', path.join(__dirname, '../..'))), AVANT = A.some(a => a.startsWith('--racine=')), D = opt('captures', ''), Cahier = require('../cahier.js');
const CHEMINS = {
  'jeu-frigo': ['courses=#courses'],
  'jeu-experiences': ['fiche=.carte[data-i="pont"]', 'deviner=#go', 'etape=[data-k="0"]', '#suite!', '#suite!', '#suite!', 'observer=#suite', 'noter=[data-k="1"]', 'comprendre=#garder', '#fini!', 'carnet=#carnet'],
  'jeu-sorties': ['lieu=[data-l="escalade"]', 'mur=[data-p="0"]', '#maison!', 'question=[data-p="1"]', 'juste=[data-r="0"]', '#maison!', 'defis=[data-p="2"]', 'souvenir=[data-d="poteau"]', 'bravo=#garder', 'carnet=#voir', '#maison!', '[data-l="metiers"]!', 'ville=[data-p="0"]', '#maison!', '#maison!', '[data-l="circulation"]!', 'carrefour=[data-p="0"]'],
  'jeu-plante': ['adopter=#adopter', 'fiche=#oui', 'feuilles=#soin', 'terre=[data-f="molles"]', 'decider=[data-t="seche"]', 'conseil=[data-g="1"]', 'photo=#suite', 'bravo=#garder', '#maison!', 'carnet=#carnet', 'enigme=#lire', '#maison!', '#maison!', '#maison!', 'docteur=#docteur', 'malade=[data-k="0"]', 'question=#toucher', 'guerie=[data-r="0"]', '#suite!', '#maison!', '#maison!', 'essais=#essais', 'essai=[data-k="0"]', 'lance=[data-v="0"]']
};
const T = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.svg': 'image/svg+xml', '.webp': 'image/webp', '.png': 'image/png', '.jpg': 'image/jpeg', '.woff2': 'font/woff2', '.json': 'application/json', '.mp3': 'audio/mpeg' };
const srv = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[path.extname(f)] || 'application/octet-stream' }); r.end(e ? '' : b); }); });
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
const regarder = () => {
  const l = [], W = innerWidth, vu = e => { const r = e.getBoundingClientRect(); return r.width > 2 && r.height > 2 && getComputedStyle(e).visibility !== 'hidden'; }, nom = e => (e.id || e.className || e.tagName) + ' « ' + (e.innerText || e.getAttribute('aria-label') || '').trim().slice(0, 40) + ' »', m = document.querySelector('main') || document.body;
  if (document.documentElement.scrollWidth > W + 1 || m.scrollWidth > m.clientWidth + 1) l.push('wider than the screen');
  document.querySelectorAll('button, a[href], input').forEach(e => { if (!vu(e)) return; const r = e.getBoundingClientRect(), bouton = e.tagName === 'BUTTON';
    if (r.right > W + 1 || r.left < -1) { let p = e.parentElement, d = false; for (; p; p = p.parentElement) if (/auto|scroll/.test(getComputedStyle(p).overflowX) && p.scrollWidth > p.clientWidth + 1 && p !== m) d = true; if (!d) l.push('out of the screen: ' + nom(e)); }
    if (bouton && (r.width < 43.5 || r.height < 43.5)) l.push('small ' + Math.round(r.width) + 'x' + Math.round(r.height) + ': ' + nom(e));
    if (bouton && e.scrollWidth > e.clientWidth + 2) l.push('cut: ' + nom(e));
    const x = r.left + r.width / 2, y = r.top + r.height / 2; if (y > 0 && y < innerHeight && x > 0 && x < W) { const q = document.elementFromPoint(x, y); if (q && !e.contains(q) && !q.contains(e)) { const s = q.closest('header, #perso, #qui-joue, button, a'); if (s && s.tagName !== 'HEADER') l.push('covered: ' + nom(e) + ' by ' + nom(s)); } } });
  document.querySelectorAll('main h1, main h2, main h3, main p, main b, main span').forEach(e => { if (!vu(e) || !e.textContent.trim()) return; const s = getComputedStyle(e); if (/hidden|clip/.test(s.overflowX) && e.scrollWidth > e.clientWidth + 2) l.push('text cut: ' + nom(e)); const r = e.getBoundingClientRect(); if (r.right > W + 2) l.push('text out: ' + nom(e)); });
  return { l: [...new Set(l)], niveau: document.body.dataset.niveau || '', lettres: getComputedStyle(document.body).fontFamily.split(',')[0], texte: /undefined|NaN|\[object/.test(document.body.innerText) };
};
async function un(nav, B, jeu, age, taille, langue) {
  const [w, h] = taille.split('x').map(Number), t = [jeu, age, taille, langue].join(' ') + ' ', c = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: true, reducedMotion: 'reduce' }), p = await c.newPage(); p.setDefaultTimeout(6000); p.on('pageerror', e => ok(false, t + e.message)); p.on('response', r => { if (r.status() >= 400) ok(false, t + r.status() + ' ' + r.url()); });
  const photo = async k => { await p.evaluate(() => document.fonts.ready); await p.waitForTimeout(120); const x = await p.evaluate(regarder); if (!AVANT) { ok(!x.l.length, t + k + ': ' + x.l.join(' ; ')); ok(!x.texte, t + k + ': broken text'); const N = Cahier.niveau(age, 'F'); ok(x.niveau === N, t + k + ': level ' + x.niveau); ok(x.lettres === { maternelle: 'Titre', college: 'Copie' }[N] || N === 'primaire' && x.lettres === 'Lecture', t + k + ': letters ' + x.lettres); } if (D) await p.screenshot({ path: path.join(D, [jeu, String(age).padStart(2, '0'), taille, langue, k].join('_') + '.png') }); };
  try {
    await p.goto(B + 'joueurs/'); await p.evaluate(a => { Joueurs.choisir(Joueurs.creer({ nom: 'Léa', perso: 'panda', couleur: Joueurs.COULEURS[3], age: a }).id); }, age); await p.goto(B + jeu + '/?langue=' + langue); await p.waitForTimeout(500); let i = 0; await photo('0-home');
    for (const e of CHEMINS[jeu] || []) { const m = /^([\w-]+)=(.*)$/.exec(e), s = (m ? m[2] : e).replace(/!$/, ''); await p.locator(s).first().click(); if (m) await photo(++i + '-' + m[1]); }
  } catch (e) { ok(false, t + e.message.split('\n').slice(0, 3).join(' ')); } await c.close();
}
srv.listen(0, async () => {
  const jeux = A.filter(a => a[0] !== '-'), L = jeux.length ? jeux : Object.keys(CHEMINS), B = 'http://127.0.0.1:' + srv.address().port + '/', nav = await chromium.launch(), file = []; if (D) fs.mkdirSync(D, { recursive: true });
  for (const j of L) for (const a of opt('ages', '4,8,12').split(',')) for (const s of opt('tailles', '820x1180,1180x820,390x844,360x640').split(',')) for (const l of opt('langues', 'fr,en').split(',')) file.push([j, +a, s, l]);
  await Promise.all([0, 1, 2].map(async () => { for (let x; (x = file.shift());) await un(nav, B, ...x); })); await nav.close(); srv.close(); console.log(n + ' checks, ' + ko + ' failed.'); process.exit(ko ? 1 : 0);
});
