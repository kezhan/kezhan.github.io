// node joueurs/outils/academia.js [LxH] : Académia suit le joueur choisi, ne redemande ni prénom ni âge, et garde les parties d'avant.
const { chromium } = require('playwright'), { spawn } = require('child_process'), path = require('path');
const [w, h] = (process.argv[2] || '412x800').split('x').map(Number), S = process.env.S || require('os').tmpdir(), port = 8900 + w % 90;
const s = spawn('python3', ['-m', 'http.server', String(port)], { cwd: path.join(__dirname, '../..'), stdio: 'ignore' });
setTimeout(async () => {
  let ko = 0; const ok = (v, t) => { if (!v) ko++; console.log((v ? '✓ ' : '✗ ') + t); };
  const n = await chromium.launch(), c = await n.newContext({ viewport: { width: w, height: h }, hasTouch: true }), p = await c.newPage(), B = `http://127.0.0.1:${port}/`;
  p.on('pageerror', e => ok(0, e.message));
  const aller = async () => { await p.goto(B + 'academia/'); await p.waitForFunction(() => window.__pret && window.Joueurs, null, { timeout: 60000 }); await p.waitForTimeout(700); };
  const cartes = () => p.evaluate(() => [...document.querySelectorAll('#profils .profil b')].map(b => b.textContent)), voir = q => p.evaluate(q => { const e = document.querySelector(q); return !!e && !!e.offsetWidth; }, q);
  const plus = async () => { const t = p.locator('.tard'); if (await t.count()) await t.first().click(); await p.waitForTimeout(200); };
  await aller(); await p.click('#btnNouveau'); ok(await voir('#nomGardien'), 'sans joueur : on demande le prénom, comme avant');
  // deux parties d'avant : une au nom d'un joueur à venir, une à personne
  await p.evaluate(() => { E.profils = {}; [['Mia', 'poussik'], ['Zoé', 'matty']].forEach(([nom, f]) => { creerProfil(nom, 6); ajouterCompagnon(f, 4); }); });
  await p.goto(B + 'joueurs/'); await p.waitForFunction(() => window.Joueurs);
  await p.evaluate(() => { const l = ['Mia', 'Léo'].map((x, i) => Joueurs.creer({ nom: x, perso: 'renard', couleur: Joueurs.COULEURS[i], age: ['4', '8'][i] })); Joueurs.choisir(l[0].id); });
  await aller(); ok((await cartes()).join() === 'Mia,Zoé', 'Mia retrouve sa partie en premier ; celle qui n’est à personne reste : ' + await cartes());
  ok(await p.evaluate(() => P() && P().nom === 'Mia' && P().compagnons[0].niveau === 4), 'sa partie est ouverte, son compagnon est toujours au niveau 4');
  ok(/Changer de joueur|Change player/.test(await p.textContent('#btnNouveau')), 'le bouton dit « Changer de joueur »'); await p.screenshot({ path: S + '/aca1.png' });
  await p.click('#btnNouveau'); await Promise.all([p.waitForNavigation(), p.click('#joueurs-qui button:has-text("Léo")')]); await p.waitForFunction(() => window.__pret && window.Joueurs, null, { timeout: 60000 }); await p.waitForTimeout(700);
  ok((await cartes()).join() === 'Zoé' && /Léo/.test(await p.textContent('#btnNouveau')), 'Léo n’a pas encore de partie : ' + (await p.textContent('#btnNouveau')).trim());
  await p.click('#btnNouveau'); ok(!(await voir('#nomGardien')) && !(await voir('#ages')) && await voir('#heros'), 'ni prénom ni âge : seulement le héros'); await p.waitForTimeout(500); await p.screenshot({ path: S + '/aca2.png' });
  await p.click('#heros button:nth-child(3)'); await p.click('#btnCreer'); ok(await p.evaluate(() => P().nom === 'Léo' && P().age === 8 && joueurDe(P()).nom === 'Léo'), 'la partie est au nom de Léo, huit ans');
  await p.waitForTimeout(400); await plus(); await p.locator('#starters button').first().click(); await p.waitForTimeout(1800);
  ok(await p.evaluate(() => P().compagnons.length === 1), 'il a son premier compagnon');
  await aller(); ok((await cartes()).join() === 'Léo,Zoé', 'au retour, sa partie est là : ' + await cartes());
  ok(await p.evaluate(() => Object.keys(E.profils).length === 3), 'aucune partie perdue'); ok(await p.evaluate(() => Object.values(E.profils).find(x => x.nom === 'Mia').compagnons[0].niveau === 4), 'celle de Mia n’a pas bougé');
  await p.evaluate(() => Joueurs.choisir(Joueurs.liste().find(j => j.nom === 'Mia').id)); await p.goto(B + 'academia/?retour'); await p.waitForFunction(() => window.__pret, null, { timeout: 60000 }); await p.waitForTimeout(2500);
  ok(await p.evaluate(() => P() && P().nom === 'Mia' && ecranCourant === 'monde'), 'revenir d’un jeu avec un autre joueur ouvre SON village');
  console.log(`${w}x${h} : ${ko} échec(s).`); await n.close(); s.kill(); process.exit(ko ? 1 : 0);
}, 800);
