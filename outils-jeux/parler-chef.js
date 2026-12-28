// Académia : parler au Dragon du Temps avant de le combattre (academia/js/jeu/parler_chef.js). node outils-jeux/parler-chef.js [LxH] [dossier de captures]
// Le bouton n'est que chez lui, dès 6 ans, avant son premier badge ; Entrer reste le premier ; chaque mauvais choix se rattrape ; le Dragon compris commence le combat une bonne réponse plus bas, et là seulement.
'use strict';
const { chromium } = require('playwright'), { spawn } = require('child_process'), path = require('path');
const [w, h] = (process.argv[2] || '390x844').split('x').map(Number), D = process.argv[3], port = 8700 + w % 97;
const s = spawn('python3', ['-m', 'http.server', String(port)], { cwd: path.join(__dirname, '..'), stdio: 'ignore' });
setTimeout(async () => {
  let ko = 0, k = 0; const ok = (v, t) => { if (!v) ko++; console.log((v ? '✓ ' : '✗ ') + t); }, n = await chromium.launch();
  try {
    const p = await (await n.newContext({ viewport: { width: w, height: h }, hasTouch: true, reducedMotion: 'reduce' })).newPage(); p.setDefaultTimeout(20000); p.on('pageerror', e => ok(0, e.message));
    await p.route(u => u.hostname !== '127.0.0.1', r => r.abort()); await p.goto(`http://127.0.0.1:${port}/academia/`); await p.waitForFunction(() => window.__pret && window.__jeuPret && window.Joueurs, null, { timeout: 60000 });
    await p.evaluate(() => { E.profils = {}; creerProfil('Léo', 8); ajouterCompagnon('matty', 4); entrerMonde(); }); await p.waitForFunction(() => ecranCourant === 'monde' && JEU.scene.isActive('monde')); await p.waitForTimeout(900); await p.evaluate(() => fermerDialogue());
    const boutons = () => p.evaluate(() => [...document.querySelectorAll('#dlgChoix button')].map(b => b.textContent.trim() || b.getAttribute('aria-label'))), texte = () => p.evaluate(() => document.querySelector('#dlgTexte').textContent.replace(/\u00a0/g, ' '));
    const porte = id => p.evaluate(i => { fermerDialogue(); porteDuChef(i); }, id);
    const photo = async nom => { await p.waitForTimeout(60); const r = await p.evaluate(() => [...document.querySelectorAll('#dlgChoix button, #dlgTexte, #dialogue')].map(e => { const q = e.getBoundingClientRect(); return [e.tagName, e.textContent.slice(0, 30), q.left, q.top, q.right, q.bottom, e.scrollWidth > e.clientWidth + 1]; })); r.forEach(q => { if (q[2] < 0 || q[3] < 0 || q[4] > w + 1 || q[5] > h + 1 || (q[0] === 'BUTTON' && (q[5] - q[3] < 44 || q[6]))) ok(0, nom + ' : coupé, trop petit ou hors de l’écran : ' + q[1]); }); if (D) await p.screenshot({ path: `${D}/chef-${w}-${String(k++).padStart(2, '0')}-${nom}.png` }); };
    const toucher = async t => { await p.evaluate(t => { const b = [...document.querySelectorAll('#dlgChoix button')].find(b => b.textContent.includes(t)); if (!b) throw Error('pas de bouton ' + t); b.click(); }, t); await p.waitForTimeout(60); };
    const derniere = async () => { for (let i = 0; i < 4; i++) { if (await p.evaluate(() => { const b = document.querySelector('#dlgChoix button.suite'); if (b) b.click(); return !b; })) return; await p.waitForTimeout(60); } };
    const autres = await p.evaluate(() => REGIONS.filter(r => { fermerDialogue(); porteDuChef(r.id); return /Lui parler/.test(document.querySelector('#dlgChoix').textContent); }).map(r => r.id)); ok(autres.join() === 'germania', 'le bouton n’est que chez le Dragon : ' + autres);
    await porte('germania'); const b0 = await boutons(); ok(b0.length === 3 && /Entrer/.test(b0[0]), 'Entrer reste le premier : ' + b0.join(' | ')); await photo('porte');
    await toucher('Lui parler'); await photo('etonne'); await derniere(); ok((await boutons()).length === 3, 'trois paris'); await photo('pari'); await toucher('Il est méchant'); await photo('regarde'); await derniere(); await toucher('Rends-le'); ok(/fumée/.test(await texte()), 'l’ordre ferme la porte'); await toucher('Demander autrement'); await derniere(); await photo('demande'); await toucher('Pourquoi le gardes-tu');
    ok(/méchanceté/.test(await texte()) && /je reste seul/.test(await texte()), 'le pari est relu, le Dragon répond'); await photo('reponse'); await derniere(); await photo('place'); await toucher('Et le compagnon'); await photo('decide');
    await toucher('Le lui laisser'); ok(/Lui laisser un prisonnier, non/.test(await texte()), 'comprendre n’est pas tout accepter'); await photo('laisse'); await toucher('Essayer autrement'); await toucher('bête'); ok(!await p.evaluate(() => chefCompris('germania')), 'vexer n’ouvre rien'); await toucher('Essayer autrement'); await toucher('Dire non'); await derniere(); await photo('promis'); ok(await p.evaluate(() => chefCompris('germania')), 'le Dragon est compris, et c’est gardé');
    const garde = await p.evaluate(() => JSON.stringify(localStorage).includes('compris')); ok(garde, 'écrit dans la partie');
    await porte('germania'); ok((await boutons()).length === 2 && /moins fort/.test(await texte()), 'on ne le redemande pas'); await photo('compris');
    // la vie au début du combat, lue dans la barre que voit l'enfant
    const vies = await p.evaluate(async () => { const L = [], m0 = monterArene; let vu = null; window.__o = null; const essai = (id, boss) => new Promise(r => { monterArene = (c, o, R) => { r([o.pv, o.pvMax, o.coup]); return new Proxy({}, { get: () => () => new Promise(() => {}) }); }; lancerCombat(id, boss).catch(() => {}); });
      for (const [id, boss, badge] of [['germania', true, 0], ['germania', false, 0], ['dojo', true, 0], ['germania', true, 1]]) { regionEtat('germania').badges = badge; L.push(await essai(id, boss)); } monterArene = m0; combatEnCours++; montrer('monde'); return L; }).catch(e => e.message);
    ok(Array.isArray(vies) && vies[0][0] === vies[0][1] - vies[0][2] && vies.slice(1).every(v => v[0] === v[1]), 'une bonne réponse de moins, chez le Dragon seulement, jusqu’au badge : ' + JSON.stringify(vies));
    await p.evaluate(() => { regionEtat('germania').badges = 1; }); await porte('germania'); ok((await boutons()).length === 2 && /comme promis/.test(await texte()), 'une fois battu, il se souvient de la promesse');
    // vrai combat, jusqu'au choix de l'attaque
    await p.evaluate(() => { regionEtat('germania').badges = 0; }); await porte('germania'); await toucher('Entrer'); await p.waitForFunction(() => /baisse un peu ses griffes/.test(document.querySelector('#bulleCombat').textContent), null, { timeout: 15000 }); if (D) await p.screenshot({ path: `${D}/chef-${w}-99-combat.png` }); await p.waitForFunction(() => !document.querySelector('#panneau').classList.contains('cache') && document.querySelectorAll('#panneau button').length > 1); ok(1, 'le combat commence, avec sa phrase');
    await p.evaluate(() => { P().compris = {}; P().age = 5; }); ok(!await p.evaluate(() => peutParlerAuChef('germania')), 'à 5 ans, un seul gros bouton, comme avant');
  } catch (e) { ok(0, e.message.split('\n')[0]); }
  console.log(`${w}x${h} : ${ko} échec(s).`); await n.close(); s.kill(); process.exit(ko ? 1 : 0);
}, 700);
