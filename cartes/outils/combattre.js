// node cartes/outils/combattre.js LxH [dossier|-] [perdre|petit] [3d] : prépare un personnage et joue un combat entier. Seuls des personnages se battent ; le conseil équipe ; une combinaison pose son calcul ; l'erreur revient ; battu, on répare et on gagne son paquet.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), [L, H] = (process.argv[2] || '1024x768').split('x').map(Number), D = process.argv[3] && process.argv[3] !== '-' ? process.argv[3] : '', PERDRE = process.argv.includes('perdre'), PETIT = process.argv.includes('petit'), VOL = process.argv.includes('3d');
const T = { js: 'text/javascript', css: 'text/css', html: 'text/html', webp: 'image/webp', png: 'image/png', woff2: 'font/woff2', json: 'application/json', svg: 'image/svg+xml' }; let ko = 0, n = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + L + 'x' + H + ' ' + t); } };
const s = http.createServer((q, r) => { let f = path.join(R, decodeURIComponent(q.url.split('?')[0])); if (/\/$/.test(f)) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(b); }); }).listen(0, async () => {
  const B = 'http://127.0.0.1:' + s.address().port + '/', nav = await require('playwright').chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), p = await nav.newPage({ viewport: { width: L, height: H }, reducedMotion: VOL ? 'no-preference' : 'reduce' }), vu = {}, limite = Date.now() + (VOL ? 100000 : 60000); p.setDefaultTimeout(8000);
  const nom = t => path.join(D, 'cb-' + t + (PERDRE ? '-p' : PETIT ? '-petit' : '') + '-' + L + '.png');
  p.on('pageerror', e => ok(0, e.message)); p.on('response', r => { if (r.status() === 404) ok(0, 'introuvable ' + r.url().replace(B, '')); });
  const photo = async t => { if (vu[t]) return; vu[t] = 1; if (D) await p.screenshot({ path: nom(t) }); const x = await p.evaluate(() => { const e = document.querySelector('.panneau, .prepa, .fin'), l = []; if (e && e.scrollWidth > e.clientWidth + 2) l.push('large'); if (document.documentElement.scrollWidth > innerWidth + 1) l.push('page'); for (const b of document.querySelectorAll('.jeu button')) { const r = b.getBoundingClientRect(); if (r.width && (r.height < 38 || r.width < 38)) l.push('petit bouton ' + b.textContent.slice(0, 20)); } const a = document.querySelector('.lancer'); if (a && a.getBoundingClientRect().bottom > innerHeight + 1) l.push('bouton caché'); return l.join(', '); }); ok(!x, t + ' : ' + x); };
  const clic = q => p.locator(q).first().click();
  try {
    await p.goto(B + 'joueurs/'); await p.evaluate(age => { const j = Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age }); Joueurs.choisir(j.id); const c = {}; ['newton', 'alkhwarizmi', 'curie', 't-rex', 'soleil', 'orage', 'volcan', 'narval', 'addition', 'x2', 'prisme', 'levier', 'tardigrade', 'pieuvre', 'axolotl'].forEach(k => { c[k] = { n: 1 }; }); localStorage.setItem(Joueurs.album(j), JSON.stringify({ depart: 1, paquets: 0, cartes: c, evo: { addition: 5, newton: 2 } })); }, PETIT ? '4' : '9');
    await p.addInitScript(() => { const f = window.setTimeout; window.setTimeout = (g, ms, ...a) => f(g, Math.min(ms || 0, 60), ...a); });   // les pauses raccourcies
    await p.goto(B + 'cartes/duel.html' + (VOL ? '' : '?plat')); await p.waitForSelector('.lancer'); await photo('prepa');
    const gens = await p.evaluate(() => [...document.querySelectorAll('.rang-choix [data-id]')].map(b => b.dataset.id)); ok(gens.length === 4 && !gens.includes('soleil') && !gens.includes('t-rex'), 'seuls des personnages se battent : ' + gens);
    await clic('[data-id="moi"]'); await photo('moi'); await clic('[data-allure="mei"]'); await clic('[data-id="newton"]');
    if (!PETIT) {
      const avant = await p.evaluate(() => { const E = Equipement; return { m: E.meilleure(Combat.etat().kit, 6).force }; }); await clic('[data-place="energie"]'); await photo('energie'); await clic('[data-id="soleil"]'); await clic('[data-place="c0"]'); await photo('cartes');
      for (let i = 0; i < 4; i++) { const c = p.locator('.ajoute'); if (!await c.count()) break; await c.click(); } await clic('.auto');
      const k = await p.evaluate(() => { const E = Equipement, k = Combat.etat().kit; return { k, duos: E.duos(k).length, ok: E.bilan(k).filter(x => x.ok).length, m: E.meilleure(k, 6).force }; }); ok(k.k.energie && k.k.cartes.length === 3, 'le conseil remplit l’équipement'); ok(k.ok >= 4, 'au moins 4 points sur 5 : ' + k.ok); ok(k.m >= avant.m, 'une plus belle frappe'); await photo('pret');
    }
    await clic('.lancer'); let rate = 0, tours = 0, combos = 0;
    if (VOL) { await p.waitForSelector('.vivant canvas', { timeout: 25000 }); await p.waitForFunction(() => document.querySelectorAll('.vivant canvas').length === 2, null, { timeout: 25000 }); await p.waitForTimeout(600); if (D) await p.screenshot({ path: nom('scene') }); }
    while (Date.now() < limite) {
      const e = await p.evaluate(() => { const v = x => document.querySelector(x), q = Question.enCours; return v('.reparer,.rejouer') ? 'fin' : v('.panneau .suite') ? 'suite' : v('.coups [data-fait]') ? 'coups' : v('.coups [data-carte]') ? 'defense' : v('[data-avis]') ? 'affirme' : v('.q-rep:not(:disabled)') ? (q && q.reponse != null ? 'moteur' : 'carte') : 'attend'; });
      if (e === 'fin') { if (!await p.locator('.reparer').count()) break; await photo('bilan'); vu.reparable = 1; await clic('.reparer'); }
      else if (e === 'suite') { await photo('explication'); await clic('.panneau .suite'); }
      else if (e === 'coups') {
        await photo('tour'); if (await p.locator('[data-tresor]').count()) { const a = await p.evaluate(() => { const m = Combat.etat().moi; return m.pv + m.en * 1000 + m.elan; }); await clic('[data-tresor]'); vu.tr = (vu.tr || 0) + 1; ok(await p.evaluate(a => { const m = Combat.etat().moi; return m.pv + m.en * 1000 + m.elan >= a && m.sac.some(o => o.servi); }, a), 'le trésor agit'); await photo('tresor'); } tours++; const libres = '.coups [data-carte]:not(:disabled)[aria-pressed="false"]';
        if (await p.locator('[data-fait="revanche"]').count()) { vu.r = 1; await photo('revanche'); await clic('[data-fait="revanche"]'); }
        else if (!PERDRE && tours % 2 === 0 && await p.locator(libres).count()) { for (let i = 0; i < 3 && await p.locator(libres).count(); i++) await clic(libres); await photo('chaine'); combos++; await clic('[data-fait="combiner"]'); }
        else await clic(tours % 3 === 0 && await p.locator('[data-fait="savoir"]').count() ? '[data-fait="savoir"]' : '[data-matiere="' + ['maths', 'logique', 'sciences'][tours % 3] + '"]');
      }
      else if (e === 'defense') { await photo('defense'); vu.def = 1; await clic(PERDRE ? '.coups [data-carte=""]' : '.coups [data-carte]:not([data-carte=""])'); }
      else if (e === 'affirme') { await photo('affirme'); vu.aff = 1; const v = await p.evaluate(() => Question.enCours.sait); if (v) vu.sait = 1; else vu.sait0 = 1; await clic('[data-avis="' + (PERDRE ? (v ? '' : '1') : v ? '1' : '') + '"]'); }
      else if (e === 'attend') await p.waitForTimeout(30);
      else { await photo('question-' + e); const haut = await p.evaluate(() => { const z = document.querySelector('.panneau'), b = document.querySelector('.q-ligne .ecoute'); if (!z || !b) return true; z.scrollTop = 0; return b.getBoundingClientRect().top >= z.getBoundingClientRect().top - 1; }); ok(haut, 'la première ligne de la question reste visible'); const faux = await p.locator('.revoir').count() ? false : PERDRE ? true : !rate; const ici = await p.evaluate(({ faux, e }) => { const q = Question.enCours, l = [...document.querySelectorAll('.q-rep:not(:disabled)')], x = l.find(b => (e === 'moteur' ? b.dataset.v === q.reponse : !!b.dataset.ok) !== faux); if (x) x.click(); return !!x; }, { faux, e }); if (faux) rate++; ok(ici, 'un bouton pour répondre (' + e + ')'); }
      await p.waitForTimeout(40);
    }
    const f = await p.evaluate(() => ({ t: (document.querySelector('.fin') || {}).textContent || '', p: Album.lire().paquets })); await photo('fin');
    ok(/« /.test(f.t), 'une citation à la fin'); ok(f.p >= 1, 'un paquet gagné, ' + f.t.slice(0, 80)); ok(rate, 'une erreur'); ok(vu.tr, 'un trésor a servi'); ok(vu.aff, 'j’ai posé une question'); if (PERDRE) ok(vu.reparable, 'battu, on répare'); else { ok(vu.r || vu.reparable, 'l’erreur est revenue'); ok(combos, 'une combinaison'); }
    console.log(tours + ' tours, ' + combos + ' combinaisons');
  } catch (x) { ok(0, x.message.split('\n')[0]); await photo('arret'); }
  await nav.close(); s.close(); console.log(L + 'x' + H + ' ' + process.argv.slice(4).join(' ') + ' : ' + n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
});
