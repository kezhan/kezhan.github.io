// node joueurs/outils/academia-tour.js [LxH] [ecrans|combats] : Académia de bout en bout, sans rien juger d'autre que les erreurs et les débordements.
// ecrans : chaque écran ouvert et photographié ($S) ; combats : les six îles et leurs chefs, joués au hasard une minute. En anglais : node outils-jeux/langues.js jouer joueurs/outils/academia-tour.js 1180x820 ecrans
const { chromium } = require('playwright'), { spawn } = require('child_process'), path = require('path');
const [w, h] = (process.argv[2] || '1180x820').split('x').map(Number), PART = process.argv[3] || 'ecrans', S = process.env.S || require('os').tmpdir(), port = 8300 + w % 90 + (PART === 'combats' ? 100 : 0);
const s = spawn('python3', ['-m', 'http.server', String(port)], { cwd: path.join(__dirname, '../..'), stdio: 'ignore' });
setTimeout(async () => {
  let ko = 0, k = 0; const ok = (v, t) => { if (!v) ko++; console.log((v ? '✓ ' : '✗ ') + t); }, n = await chromium.launch();
  try {
    const p = await (await n.newContext({ viewport: { width: w, height: h }, hasTouch: true, reducedMotion: 'reduce' })).newPage(); p.setDefaultTimeout(20000); p.on('pageerror', e => ok(0, e.message));
    await p.route(u => u.hostname !== '127.0.0.1', r => r.abort()); await p.goto(`http://127.0.0.1:${port}/academia/`); await p.waitForFunction(() => window.__pret && window.__jeuPret && window.Joueurs, null, { timeout: 60000 });
    const photo = async (nom, ms) => {
      await p.waitForTimeout(ms || 500); const d = await p.evaluate(() => [...document.querySelectorAll('button, h1, h2, h3, p, .etiquette, .bulle')].filter(e => { const r = e.getBoundingClientRect(), c = getComputedStyle(e); return r.width && c.visibility !== 'hidden' && !e.closest('[hidden]') && (e.scrollWidth > e.clientWidth + 3 && c.display !== 'inline' && c.overflowX !== 'auto' || r.right > innerWidth + 2 && !e.closest('.fleche,[style*="overflow"]')); }).map(e => (e.id || e.className) + ' « ' + e.textContent.trim().slice(0, 50) + ' »'));
      if (d.length) console.log('  déborde, ' + nom + ' : ' + d.slice(0, 5).join(' ; ')); await p.screenshot({ path: `${S}/tour-${w}-${String(++k).padStart(2, '0')}-${nom}.png` });
    };
    const essai = async (nom, f, a, ms) => { try { await p.evaluate(f, a); await photo(nom, ms); } catch (e) { ok(0, nom + ' : ' + e.message.split('\n')[0]); } };
    const cadeau = async () => { await p.waitForTimeout(1500); await p.evaluate(() => document.querySelectorAll('div').forEach(d => { const q = d.shadowRoot || d; if (/Tes récompenses|rewards give/.test(q.textContent) && getComputedStyle(d).position === 'fixed') { const b = q.querySelector('button'); if (b) b.click(); } })); };
    const partie = () => p.evaluate(() => { E.profils = {}; creerProfil('Léo', 8); ajouterCompagnon('matty', 7); ajouterCompagnon('poussik', 6); const q = P(); q.etincelles = 400; REGIONS.forEach((r, i) => { if (i < 4) regionEtat(r.id).badges = 1; }); sauver(); });
    if (PART === 'ecrans') {
      await photo('accueil'); await p.click('#btnNouveau'); await photo('creation'); await p.fill('#nomGardien', 'Léo'); await p.click('#ages button:nth-child(4)'); await p.click('#heros button:nth-child(2)'); await p.click('#btnCreer'); await photo('choix', 900);
      await partie(); await p.evaluate(() => entrerMonde()); await p.waitForFunction(() => ecranCourant === 'monde' && JEU.scene.isActive('monde')); await cadeau(); await photo('village', 1800);
      for (const r of await p.evaluate(() => REGIONS.map(r => r.id))) await essai('porte-' + r, i => { fermerDialogue(); porteDuChef(i); }, r, 350);
      await p.evaluate(() => fermerDialogue()); await essai('missions', () => ouvrirMissions()); await p.evaluate(() => fermerMissions());
      await essai('sac', () => ouvrirEquipe()); for (let i = 1; i < 9; i++) { const la = await p.evaluate(i => { const b = [...document.querySelectorAll('#equipe [role=tab], #equipe .onglets button, #equipe .onglet')][i]; if (b) b.click(); return !!b; }, i); if (la) await photo('sac' + i, 400); }
      await p.evaluate(() => { document.querySelector('#equipe [role=tab], #equipe .onglets button').click(); }); await essai('fiche', () => ouvrirFiche(P().compagnons[0].famille || 'matty')); await p.evaluate(() => fermerEquipe());
      await essai('parents', () => { ouvrirParents(); }); for (let i = 1; i < 8; i++) { const la = await p.evaluate(i => { const b = [...document.querySelectorAll('#parents .onglets button, #parents .onglet')][i]; if (b) b.click(); return !!b; }, i); if (la) await photo('parents' + i, 400); } await p.evaluate(() => fermerParents());
      const plein = { plan: 'ouvrirPlan', passages: 'ouvrirPassages', jardin: 'ouvrirJardin', coupole: 'ouvrirCoupole', reserve: 'ouvrirReserve', noel: 'ouvrirNoel', kleeschen: 'ouvrirKleeschen', boutique: 'ouvrirBoutique' };
      for (const q in plein) if (await p.evaluate(f => { try { return typeof eval(f) === 'function'; } catch (e) { return false; } }, plein[q])) { await essai(q, f => { eval(f)(); }, plein[q], 900); await p.evaluate(() => montrer('monde')); } else console.log('  (pas de ' + plein[q] + ')');
      for (const [f, l] of [['ouvrirLieu', 'Object.keys(LIEUX_RESERVES)'], ['ouvrirChantier', 'Object.keys(CHANTIERS)'], ['ouvrirChose', "maisonsAlbum(P()).flatMap(m => (m.choses || []).map(c => c.c || c)).filter((c, i) => i % 5 === 0)"]]) {
        const nb = await p.evaluate(l => { try { return eval(l).length; } catch (e) { return 0; } }, l); if (!nb) ok(0, 'rien pour ' + f);
        for (let i = 0; i < Math.min(nb, 8); i++) { await essai(f.slice(6).toLowerCase() + i, ([f, l, i]) => eval(f)(eval(l)[i]), [f, l, i], 900); await p.evaluate(() => montrer('monde')); }
      }
    } else {
      await partie(); await p.evaluate(() => entrerMonde()); await p.waitForFunction(() => ecranCourant === 'monde' && JEU.scene.isActive('monde')); await cadeau(); let tours = 0; const L = await p.evaluate(() => REGIONS.map(r => r.id));
      for (const [i, r] of L.concat(L.slice(0, 3)).entries()) {
        await p.evaluate(([r, b]) => { fermerDialogue(); lancerCombat(r, b); }, [r, i >= 6]); const fin = Date.now() + 9000; let vu = '';
        while (Date.now() < fin) { const t = await p.evaluate(() => { document.querySelector('#bulleCombat').click(); const b = [...document.querySelectorAll('#panneau button:not([disabled]), #fin button')].filter(x => x.offsetWidth); const q = document.querySelector('#panneau').textContent.trim(); if (b.length && Math.random() < .6) b[Math.floor(Math.random() * b.length)].click(); return q; }); if (t && t !== vu) { vu = t; tours++; if (tours % 4 === 1) await photo('combat-' + r, 350); } await p.waitForTimeout(200); }
        await p.evaluate(() => { combatEnCours++; montrer('monde'); });
      }
      ok(tours > 20, tours + ' tours vus');
    }
  } catch (e) { ok(0, e.message.split('\n')[0]); }
  console.log(`${w}x${h} ${PART} : ${ko} échec(s).`); await n.close(); s.kill(); process.exit(ko ? 1 : 0);
}, 700);
