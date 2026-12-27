// node jeu-patisserie/outils/vrai.js LxH [DOSSIER] [âge] : cuisine les cinq recettes du « vrai gâteau » avec de vrais gestes, une quantité différente à chaque fois, en se trompant d'abord.
// Contrôle : une explication à chaque erreur, rien hors de l'écran, touches assez grandes, fiche juste, réussites gardées, mémoire abîmée. Serveur : python3 -m http.server 8811
'use strict';
const { chromium } = require('playwright'), [W, H] = (process.argv[2] || '390x844').split('x').map(Number), DOS = process.argv[3] && process.argv[3] !== '-' ? process.argv[3] : '', AGE = process.argv[4] || '8', soucis = new Set();
(async () => {
  const b = await chromium.launch(), p = await (await b.newContext({ viewport: { width: W, height: H } })).newPage(), U = 'http://localhost:8811/', dit = (ok, t) => { if (!ok) soucis.add(t); };
  p.on('pageerror', e => soucis.add('erreur : ' + e.message)); await p.route(u => !/localhost/.test(u.host), r => r.abort()); await p.addInitScript(() => { window.__vite = 1; });
  const attends = ms => p.waitForTimeout(ms), photo = async n => { if (DOS) await p.screenshot({ path: `${DOS}/vr-${W}-${AGE}-${n}.png` }); };
  const mesure = async ou => (await p.evaluate(() => { const r = [], w = innerWidth, h = innerHeight, jeu = !document.getElementById('jeu').hidden; if (document.documentElement.scrollWidth > w + 1) r.push('la page déborde en largeur');
    document.querySelectorAll('button, a, h1, h2, #dit, .mesure').forEach(e => { const q = e.getBoundingClientRect(), t = (e.getAttribute('aria-label') || e.textContent).trim().slice(0, 34); if (!q.width) return; if (q.left < -1 || q.right > w + 1 || jeu && (q.bottom > h + 1 || q.top < -1)) r.push('hors écran : ' + t); if (e.scrollWidth > e.clientWidth + 2 && e.tagName === 'BUTTON') r.push('texte trop long : ' + t); if (e.tagName === 'BUTTON' && Math.min(q.width, q.height) < 43.5) r.push('petite touche : ' + t); });
    const c = document.querySelector('.panneau'); if (jeu && c.scrollHeight > c.clientHeight + 2) r.push('panneau à faire défiler (' + c.scrollHeight + ' > ' + c.clientHeight + ')'); if (/undefined|NaN|null/.test(document.querySelector('main').innerHTML)) r.push('texte abîmé'); return r; })).forEach(x => soucis.add(ou + ' : ' + x));
  const E = () => p.evaluate(() => { const S = Vrai.etat(); return { v: S.v, but: S.but, max: S.max, amis: S.amis, parts: S.parts, t: S.t, debut: S.debut, duree: S.duree, phase: S.phase, n2: S.n2, cuit: S.cuit }; }), a = n => p.click(`[data-a="${n}"]`);
  const non = async ou => dit(await p.evaluate(() => document.getElementById('consigne').className === 'non' && document.getElementById('dit').textContent.length > 15), ou + ' : erreur sans explication');
  const fini = async ou => { try { await p.waitForFunction(() => !document.getElementById('suite').hidden, null, { timeout: 6000 }); } catch (e) { await photo('bloque'); throw new Error(ou + ' : on ne peut pas continuer'); } };
  const questionHeure = async ou => { const s = await E(), bon = s.debut + s.duree; if (!(await p.$('[data-h]'))) return; for (const h of await p.$$eval('[data-h]', l => l.map(x => +x.dataset.h))) if (h !== bon) { await p.click(`[data-h="${h}"]`); await non(ou); await mesure(ou + ', heure fausse'); } await photo(ou.replace(/\W+/g, '-') + '-heure'); await p.click(`[data-h="${bon}"]`); };
  await p.goto(U + 'joueurs/'); await p.evaluate(x => Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: x }).id), AGE);
  try {
    await p.goto(U + 'jeu-patisserie/'); await p.evaluate(() => [...document.querySelectorAll('.porte')].find(e => e.offsetWidth).click()); await attends(500); await photo('00-vitrine');
    dit(await p.evaluate(() => { const q = document.getElementById('versVrai').getBoundingClientRect(); return q.width > 80 && q.left >= 0 && q.right <= innerWidth && q.height >= 44 && q.bottom <= innerHeight; }), 'la porte « Le vrai gâteau » ne va pas');
    await p.click('#versVrai'); await p.waitForURL(/vrai/); await attends(300); await mesure('choix'); await photo('01-choix');
    const R = await p.evaluate(() => Vrai.RECETTES.map(r => ({ id: r.id, f: r.f.length, e: r.etapes })));
    for (let i = 0; i < R.length; i++) {
      const r = R[i], k = [1, 2, 0, 1, 1][i]; await p.click(`.recette[data-i="${i}"]`); await mesure(r.id + ' fiche'); await p.click(`.quantite[data-k="${k}"]`); await mesure(r.id + ' fiche ' + k); await photo(`${i + 1}00-fiche`); await p.click('#cuisiner');
      for (let n = 0; n < r.e.length; n++) {
        const e = r.e[n], g = e[0], ou = `${r.id} ${n + 1} ${g}`, nom = `${i + 1}${String(n + 1).padStart(2, '0')}-${g}`; await attends(60); await mesure(ou); let s = await E();
        if (g === 'peser' || g === 'verser') {
          await a('ok'); await non(ou + ' vide'); const q = await (await p.$('#verser')).boundingBox(); await p.mouse.move(q.x + q.width / 2, q.y + q.height / 2); await p.mouse.down();
          await p.waitForFunction(() => Vrai.etat().v >= Vrai.etat().but * .6, null, { timeout: 15000 }); await photo(nom); await p.waitForFunction(() => Vrai.etat().v >= Vrai.etat().but * 1.05 + 10, null, { timeout: 15000 }); await p.mouse.up();
          s = await E(); await attends(120); dit((await E()).v === s.v, ou + ' : continue de verser, doigt levé'); await a('ok'); await non(ou + ' trop'); await mesure(ou + ', trop'); for (let x = 0; x < 60 && (await E()).v > s.but; x++) await a('moins'); await a('ok');
        } else if (g === 'pots' || g === 'oeufs' || g === 'peseoeufs') { for (let x = 0; x <= s.but; x++) await a('un'); await a('ok'); await non(ou); await mesure(ou + ', trop'); await a('enleve'); await photo(nom); await a('ok'); }
        else if (g === 'demi') { await photo(nom); await p.click('[data-pot="0.25"]'); await non(ou); await p.click(`[data-pot="${s.but}"]`); }
        else if (g === 'melange') { const c = await p.evaluate(() => { const s = document.querySelector('#scene svg'), q = s.createSVGPoint(), m = s.getScreenCTM(); q.x = 300; q.y = 370; const r = q.matrixTransform(m); return [r.x, r.y, m.a]; }); await p.mouse.move(c[0] + 70 * c[2], c[1]); await p.mouse.down(); for (let x = 1; x <= 90; x++) { await p.mouse.move(c[0] + Math.cos(x * .4) * 70 * c[2], c[1] + Math.sin(x * .4) * 45 * c[2]); if (x === 40) await photo(nom); if (await p.isVisible('#suite')) break; } await p.mouse.up(); }
        else if (g === 'repos') { await photo(nom); await questionHeure(ou); }
        else if (g === 'four') { await a('ok'); await non(ou); await photo(nom); for (let x = 0; x < 20 && (await E()).t < e[1]; x++) await a('chaud'); await a('ok'); await attends(50); await mesure(ou + ', heure'); await questionHeure(ou); }
        else if (g === 'poele') { await a('retourne'); await non(ou); for (let x = 0; x < 3; x++) { await p.waitForFunction(() => Vrai.etat().cuit === 1, null, { timeout: 6000 }); if (!x) await photo(nom); await a('retourne'); await attends(60); } }
        else if (g === 'partage') { if (e[1] === 'pile') { if (await p.$('[data-a="distribue"]')) await a('distribue'); else { const bon = Math.floor(s.parts / s.amis); for (const c of await p.$$eval('[data-c]', l => l.map(x => +x.dataset.c))) if (c !== bon) { await p.click(`[data-c="${c}"]`); await non(ou); } await mesure(ou + ', erreurs'); await p.click(`[data-c="${bon}"]`); } }
          else { for (let x = 0; x < s.amis; x++) await a('ppart'); await photo(nom); await a('servir'); await p.waitForSelector('[data-a="recoupe"]', { timeout: 6000 }); await non(ou); await mesure(ou + ', inégal'); await photo(nom + '-inegal'); await a('recoupe'); while ((await E()).parts % s.amis || (await E()).parts < 6) await a('ppart'); await a('servir'); } }
        await fini(ou); await attends(200); await mesure(ou + ', réussi'); await photo(nom + '-ok'); await p.click('#suite');
      }
      await attends(100); await mesure(r.id + ' fin'); await photo(`${i + 1}99-fin`); dit(await p.evaluate(() => document.querySelectorAll('.papier li').length >= 6), r.id + ' : fiche trop courte'); await p.click('#autre');
    }
    dit(await p.evaluate(() => JSON.parse(localStorage['patisserie-v1-vrais']).length === 5 && document.querySelectorAll('.recette.faite').length === 5), 'réussites pas gardées');
    for (const x of ['"zut"', '[7,null]', '{"muet":3}', '{{{']) { await p.evaluate(v => { localStorage['patisserie-v1-journal'] = v; localStorage['patisserie-v1-vrais'] = v; }, x); await p.reload(); dit(await p.evaluate(() => document.querySelectorAll('.recette').length === 5), 'mémoire abîmée : ' + x); }
  } catch (e) { soucis.add('arrêt : ' + e.message.split('\n')[0]); await photo('arret'); }
  await b.close(); console.log(`${W}x${H}, ${AGE} ans : ` + ([...soucis].join('\n  ') || 'tout va bien')); process.exit(soucis.size ? 1 : 0);
})();
