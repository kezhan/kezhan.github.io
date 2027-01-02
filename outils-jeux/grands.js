// Plus de 12 ans : chaque jeu s'ouvre à 14 et à 35 ans, sur sa page d'entrée puis un écran plus loin. Rien ne casse, rien n'est vide, et le jeu reçoit un âge qu'il connaît (12).
//   node outils-jeux/grands.js [jeu-x…] [--ages=14,17,35] [--part=1/4] [--taille=390x844] [--langue=fr] [--captures=DOSSIER]
// « api/ping » : l'île aux mots demande si elle a un serveur, le non est prévu.
// Ce qui reste à l'œil : l'allure. Les jeux du cahier sont regardés écran par écran par cahier/outils/jeux.js --ages=14,17,35.
'use strict';
const C = require('./tous.js'), fs = require('fs'), path = require('path'), { chromium } = require('playwright'), R = path.join(__dirname, '..'), A = process.argv.slice(2);
const AGES = (C.option('ages') || '14,35').split(',').map(Number), [L, H] = (C.option('taille') || '390x844').split('x').map(Number), LG = C.option('langue') || 'fr', CAP = C.option('captures'), [P, N] = (C.option('part') || '1/1').split('/').map(Number);
const STYLE = a => a >= 25 ? 'adulte' : a >= 18 ? 'universite' : a >= 15 ? 'lycee' : 'college', PING = /\/ile-aux-mots\/api\/ping$/, PASSE = /net::ERR_|GPU stall|WebGL|fonts\.g/; let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
// ce que l'on voit : des mots, ou une image qui n'est pas d'une seule couleur ; et au moins une chose à toucher
const voir = () => {
  const vu = e => { const r = e.getBoundingClientRect(), s = getComputedStyle(e); return r.width > 2 && r.height > 2 && r.bottom > 0 && r.top < innerHeight && s.visibility !== 'hidden' && +s.opacity > 0.05; }, q = s => [...document.querySelectorAll(s)].filter(vu);
  const J = window.Joueurs && Joueurs.actif(), t = document.body.innerText || '';
  return { mots: t.trim().length, images: q('svg, img, canvas').length, touche: q('button, a[href], input, canvas, [role=button]').length, casse: (/undefined|\bNaN\b|\[object/.exec(t) || [''])[0], large: document.documentElement.scrollWidth - innerWidth, age: J && J.age, vrai: J && Joueurs.vraiAge(J), cahier: !!window.Cahier && document.body.classList.contains('cahier'), niveau: document.body.dataset.niveau || '' };
};
(async () => {
  const noms = A.filter(a => a[0] !== '-').map(a => a.replace(/\/$/, '')), jeux = noms.length ? noms : C.dossiers().filter(d => fs.existsSync(path.join(R, d, 'index.html'))), file = []; jeux.forEach((j, i) => { if (i % N === P - 1) AGES.forEach(a => file.push([j, a])); });
  const s = await C.serveur(), B = 'http://127.0.0.1:' + s.address().port, nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }); if (CAP) fs.mkdirSync(CAP, { recursive: true });
  async function un(jeu, age) {
    const t = jeu + ' à ' + age + ' ans : ', c = await nav.newContext({ viewport: { width: L, height: H }, hasTouch: true, reducedMotion: 'reduce' }), p = await c.newPage(); p.setDefaultTimeout(20000); await c.route(u => u.origin !== B, r => r.abort());
    p.on('pageerror', e => ok(false, t + 'erreur ' + String(e.message).slice(0, 200))); p.on('console', m => { if (m.type() === 'error' && !PASSE.test(m.text()) && !PING.test(m.location().url)) ok(false, t + 'console ' + m.text().slice(0, 160)); }); p.on('response', r => { if (r.status() >= 400 && !PING.test(r.url())) ok(false, t + r.status() + ' ' + r.url().slice(B.length)); });
    await c.addInitScript(([a, b]) => { if (location.origin === b && !localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'jessai1', courant: 'jessai1', repris: {}, liste: [{ id: 'jessai1', nom: 'Lou', perso: 'panda', couleur: '#e2543b', age: 12, grand: a, tenue: {} }] })); }, [age, B]);
    async function regarder(ou) {
      const x = await p.evaluate(voir); ok(x.mots > 8 || x.images > 0, t + ou + ' vide'); ok(x.touche > 0, t + ou + ' : rien à toucher'); ok(!x.casse, t + ou + ' : « ' + x.casse + ' »'); ok(x.large <= 1, t + ou + ' déborde de ' + x.large); ok(+x.age === 12 && x.vrai === age, t + ou + ' : âge lu ' + x.age + ', vrai ' + x.vrai); if (x.cahier) ok(x.niveau === STYLE(age), t + ou + ' : style ' + x.niveau);
      if (CAP) await p.screenshot({ path: path.join(CAP, jeu.replace(/\W+/g, '-') + '_' + age + '_' + L + 'x' + H + '_' + ou + '.png') }).catch(() => { });
    }
    try {
      await p.goto(B + '/' + jeu + '/?langue=' + LG, { waitUntil: 'load' }); await p.waitForTimeout(1200); await regarder('entrée');
      // un écran plus loin : la première grande chose à toucher de la page, hors de l'en-tête
      const q = await p.evaluateHandle(() => [...document.querySelectorAll('button, [role=button], a[href^="#"]')].find(e => { const r = e.getBoundingClientRect(); return !e.disabled && r.width >= 44 && r.height >= 44 && r.top >= 0 && r.bottom <= innerHeight && !e.closest('header, #joueurs-pastille') && !/retour|maison|son|accueil|ferm|plein/i.test(e.id + ' ' + (e.getAttribute('aria-label') || '')) && (x => x && e.contains(x))(document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2)); }) || null);
      if (q.asElement()) { await q.asElement().click({ force: true, timeout: 5000 }).catch(() => { }); await p.waitForTimeout(1200); await regarder('plus loin'); }
    } catch (e) { ok(false, t + String(e.message).split('\n')[0]); } await c.close();
  }
  await Promise.all([0, 1, 2].map(async () => { for (let x; (x = file.shift());) await un(...x); })); await nav.close(); s.close(); console.log(jeux.length + ' jeux, ' + n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
})();
