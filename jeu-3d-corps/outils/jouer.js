// Joue vraiment chaque mission des trois séries, avec une erreur exprès à chaque étape. Aucune erreur de console tolérée.
//   node outils/jouer.js                  # les deux âges, 1180x820
//   node outils/jouer.js 7 390 844        # un âge, une taille
//   CAPTURES=dossier  CALME=1  SANS_PAQUET=1  DEBUT=3 FIN=5
const { serveur, navigateur, page, pret, vite, jouer, ou } = require('./commun.js');
const fs = require('fs'), path = require('path');
let boutons;
(async () => {
  const ages = process.argv[2] ? [+process.argv[2]] : [4, 7, 9], W = +(process.argv[3] || 1180), H = +(process.argv[4] || 820);
  const cap = process.env.CAPTURES, D = +(process.env.DEBUT || 1), F = +(process.env.FIN || 99), soucis = [];
  if (cap) fs.mkdirSync(cap, { recursive: true });
  const s = await serveur(), nav = await navigateur();
  const p = await page(nav, W, H, soucis, { calme: !!process.env.CALME, sansPaquet: !!process.env.SANS_PAQUET });
  boutons = async p => { for (const [n, l, dehors] of await p.evaluate(() => [...document.querySelectorAll('button, a')].filter(b => b.getClientRects().length).map(b => { const r = b.getBoundingClientRect(), z = document.getElementById('plan').contains(b); return [b.id || b.textContent, Math.min(r.width, r.height), !z && (r.left < -1 || r.right > innerWidth + 1 || r.top < -1 || r.bottom > innerHeight + 1)]; }))) { if (l < bouton[0]) bouton = [Math.round(l), n]; if (l < 44) soucis.push(`bouton de ${Math.round(l)} px : ${n}`); if (dehors) soucis.push(`bouton hors de l'écran : ${n}`); } };
  let mini = [999, ''], bouton = [999, ''];
  for (const age of ages) {
    console.log(`=== ${age} ans, ${W}×${H} ===`);
    const n = { 4: 8, 7: 9, 9: 6 }[age];
    for (let m = D; m <= Math.min(F, n); m++) {
      const t = Date.now();
      await p.goto(s.base + `?age=${age}&m=${m}&q=3`); await pret(p); await vite(p, 5);
      let e = 0;
      const r = await jouer(p, { dit: x => { soucis.push(x); }, surEtape: async (st, p) => {
        // toute cible attendue doit répondre sur au moins 44 px, tout bouton aussi
        if (st.att && st.type !== 'tunnel') { const q = await ou(p, st.att[0]); if (q) { const l = await p.evaluate(([id, q]) => window.__jeu.largeur ? window.__jeu.largeur(id, q.x, q.y) : 99, [st.att[0], q]); if (l < mini[0]) mini = [l, st.att[0]]; if (l < 44) soucis.push(`cible de ${l} px : ${st.att[0]} (${age} ans, mission ${m})`); } }
        await boutons(p);
        if (cap) { await p.waitForTimeout(300); await p.screenshot({ path: path.join(cap, `${age}-${m}-${++e}.png`) }); }
      } }).catch(x => ({ ok: false, pourquoi: x.message, aides: [] }));
      const ligne = r.ok ? '✓' : '✗'; if (!r.ok) soucis.push(`${age} ans, mission ${m} : ${r.pourquoi}`);
      console.log(` ${ligne} mission ${m} (${((Date.now() - t) / 1000).toFixed(0)} s) → ${r.fait || r.pourquoi}`);
      for (const a of new Set(r.aides)) console.log('     aide : ' + a);
      if (r.ok) {
        const g = await p.evaluate(a => ({ note: (JSON.parse(localStorage.getItem('voyage-corps')) || {})[a], deb: document.documentElement.scrollWidth > innerWidth + 1, cadeau: !document.getElementById('paquet').hidden }), age);
        if (!g.note || g.note.length < 1) soucis.push(`mission ${m} non notée`); if (g.deb) soucis.push('débordement horizontal');
        if (process.env.SANS_PAQUET && g.cadeau) soucis.push('cadeau affiché sans paquet.js');
        await p.waitForTimeout(400); await boutons(p);
        if (cap) await p.screenshot({ path: path.join(cap, `${age}-${m}-fait.png`) });
        await p.locator('#suite').tap(); if (await p.evaluate(() => window.__jeu.etat.ecran) !== 'plan') soucis.push('retour à la carte raté'); else await boutons(p);
      }
    }
  }
  await nav.close(); s.ferme();
  console.log(` plus petite cible 3D : ${mini.join(' px, ')} ; plus petit bouton : ${bouton.join(' px, ')}`);
  console.log(soucis.length ? '✗ ' + soucis.length + ' souci(s) :\n  ' + [...new Set(soucis)].join('\n  ') : '✓ aucun souci');
  process.exit(soucis.length ? 1 : 0);
})();
