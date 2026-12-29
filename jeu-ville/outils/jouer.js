#!/usr/bin/env node
/* Joue « La ville ouverte » : marcher, entrer, un défi, la course, la voiture, le plan, le taxi, le portail, un jeu et le retour.
 *   python3 -m http.server 8123 &      (depuis la racine du site)
 *   node jeu-ville/outils/jouer.js [--captures dossier] [--url http://localhost:8123/jeu-ville/] [--parties gens,maison,auto,plan,petits,lecons1,lecons2,fautes,location,copilote,rues]
 * Les parties ne dépendent pas l'une de l'autre ; elles se jouent deux par deux, une minute et demie environ (en deux fois, avec --parties, dans deux terminaux : une minute). Les règles du code sans navigateur : outils/code.js. Code de sortie 1 au moindre souci. */
'use strict';
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
const URL0 = arg('url', 'http://localhost:8123/jeu-ville/'), CAPT = arg('captures', ''), VOULUES = arg('parties', 'gens,maison,auto,plan,petits,lecons1,lecons2,fautes,location,copilote,foule,regles,rues').split(','), soucis = [];
const PARTIES = {
  async foule(o) {      // la foule : on rejoint quelqu'un, on parle, il répond ; puis en voiture, tout le monde s'écarte et personne n'est touché
    const { p, cap, ok } = await o(390, 844, true, 'paris', 30); await p.waitForFunction(() => VILLE.foule && VILLE.foule.etat().gens > 20, null, { timeout: 20000 });
    await p.evaluate(() => { const F = VILLE.foule, e = VILLE.etat, g = F.gens.filter(g => g.la && !/fuit|poursuit/.test(g.mode)).sort((a, b) => Math.hypot(a.x - e.x, a.z - e.z) - Math.hypot(b.x - e.x, b.z - e.z))[0], d = Math.hypot(g.x - e.x, g.z - e.z); if (d < 2.6) VILLE.rencontrer(g.i); else VILLE.allerA(g.x + (e.x - g.x) / d * 1.5, g.z + (e.z - g.z) / d * 1.5, () => VILLE.rencontrer(g.i)); });
    await avance(p, 9); await p.waitForSelector('#choix button', { timeout: 20000 }); await cap('rencontre'); const dit = await p.innerText('#texte'); await p.click('#choix button'); ok(await p.innerText('#texte') !== dit, 'personne ne répond'); await p.click('#suite button'); ok(await p.isHidden('#carte'), 'la rencontre ne se ferme pas'); ok(await p.evaluate(() => VILLE.foule.attend() === null), 'la personne reste plantée là');
    await p.evaluate(() => { window.PRES = 99; window.LIRE = setInterval(() => { const e = VILLE.etat; if (e.enAuto && Math.abs(e.vit) > 2) for (const g of VILLE.foule.gens) if (g.la) PRES = Math.min(PRES, Math.hypot(g.x - e.x, g.z - e.z)); }, 30); }); await p.click('#auto'); await avance(p, 1); await p.evaluate(() => { const q = VILLE.etat.portes.map(d => [Math.hypot(d.x - VILLE.etat.x, d.z - VILLE.etat.z), d]).sort((a, b) => a[0] - b[0]).find(d => d[0] > 40)[1]; VILLE.allerA(q.x, q.z); }); await avance(p, 12); await cap('voiture'); const r = await p.evaluate(() => PRES); ok(r > 1.3, 'quelqu’un est passé à ' + r.toFixed(2) + ' m de la voiture');
  },
  async gens(o) {
    const { p, cap, ok, E } = await o(390, 844, true, 'luxembourg', 30);
    await p.waitForFunction(() => VILLE.etat.donneurs[0] && VILLE.etat.donneurs[0].p, null, { timeout: 15000 }); await cap('rue');
    await p.evaluate(() => { const d = VILLE.etat.donneurs[0]; VILLE.allerA(d.x, d.z); });
    await avance(p, 9); ok(await p.evaluate(() => { const e = VILLE.etat, d = e.donneurs[0]; return Math.hypot(e.x - d.x, e.z - d.z) < 3; }), 'on n’arrive pas devant le premier passant'); await p.waitForTimeout(900); await cap('passant');
    await p.evaluate(() => VILLE.parler(VILLE.etat.donneurs[0])); await p.waitForSelector('#choix button'); await cap('defi');
    const faits = () => p.evaluate(() => Object.keys((JSON.parse(localStorage.getItem('ville-v1')) || { faits: {} }).faits).length);
    for (let q = 0; q < 14; q++) {      // le robot répond au hasard : seule une réponse juste du premier coup est gardée
      for (let i = 0; i < 4 && !(await p.$('#suite button')); i++) { const c = (await p.$$('#choix button'))[i]; if (c && await c.isEnabled()) await c.click(); await p.waitForTimeout(150); }
      if (!q) { ok(await p.$('#suite button'), 'un défi sans suite'); await cap('repondu'); } if (await faits() || q === 13) break; await p.click('#suite button'); await p.waitForTimeout(250);
    }
    ok(await faits(), 'le défi réussi n’est pas gardé'); await p.click('#suite button:last-child');
    await p.evaluate(() => VILLE.parler(VILLE.etat.donneurs.find(d => d.sorte === 'course'))); await p.waitForTimeout(400); await p.click('#suite button'); await avance(p, 1);
    const e = await E(); ok(e.course && e.reste > 5, 'la course ne part pas'); await cap('course');
  },
  async maison(o) {
    const { p, cap, ok, E } = await o(1024, 768, true, 'paris', 8);
    await p.evaluate(() => { const d = VILLE.etat.portes[2]; VILLE.poser(d.x + d.nx * 2, d.z + d.nz * 2, Math.atan2(-d.nx, -d.nz)); }); await p.waitForTimeout(1500); await cap('porte'); ok((await E()).proche, 'rien à faire devant une porte');
    await p.click('#agir'); await p.waitForFunction(() => VILLE.etat.ecran === 'salle', null, { timeout: 15000 }); await p.waitForTimeout(3000); await cap('salle');
    await p.evaluate(() => { const c = VILLE.etat.cadres[0]; VILLE.allerA(c.x + c.nx * 2.2, c.z + c.nz * 2.2); }); await avance(p, 6); await p.waitForTimeout(300); ok((await E()).proche, 'rien à faire devant un tableau');
    await p.click('#agir'); await p.waitForSelector('#suite .gros'); await cap('tableau'); await p.click('#suite .gros'); await p.waitForURL(u => !/jeu-ville/.test(String(u)), { timeout: 15000 }); await p.waitForLoadState('load'); await p.waitForTimeout(1200); await cap('jeu');
    const jeu = p.url(), r = await p.evaluate(() => { const a = document.querySelector('a[href*="jeu-ville"]'); return a && a.textContent.trim() + ' ' + a.href; }); ok(r, 'pas de retour vers la ville depuis ' + jeu); if (!r) return;
    await p.evaluate(() => { location.href = document.querySelector('a[href*="jeu-ville"]').href; }); await p.waitForFunction(() => window.VILLE && VILLE.etat.ecran === 'salle', null, { timeout: 20000 }).catch(() => ok(false, 'le retour ne ramène pas dans la maison')); await p.waitForTimeout(1500); await cap('retour');
  },
  async auto(o) {
    const { p, cap, ok, E } = await o(1024, 768, false, 'luxembourg', 14);
    await p.evaluate(() => VILLE.poser(...VILLE.rueLarge())); await p.waitForTimeout(800); await p.keyboard.press('KeyV'); await p.waitForTimeout(1200); const a = await E(); ok(a.enAuto, 'la voiture ne vient pas');
    await p.keyboard.down('ArrowUp'); await avance(p, 5); await p.waitForTimeout(1500); const b = await E(); ok(Math.hypot(a.x - b.x, a.z - b.z) > 6, 'la voiture n’avance pas'); await cap('roule'); await p.keyboard.up('ArrowUp'); await avance(p, 2);
    await p.keyboard.press('KeyV'); await p.waitForTimeout(800); ok(!(await E()).enAuto, 'on ne descend pas de la voiture');
    const c = await E(); await p.keyboard.down('ArrowDown'); await avance(p, 1.5); await p.keyboard.up('ArrowDown'); const d = await E(); ok(Math.hypot(c.x - d.x, c.z - d.z) > 1, 'les flèches ne font pas marcher');
  },
  async rues(o) {      // la boussole : le nord de la petite carte est le vrai nord ; la plaque dit la rue où l'on est ; une rue raconte ; le grand plan porte les noms
    for (const [ville, rue, w, h] of [['paris', 'Rue Quincampoix', 390, 844], ['luxembourg', 'Place Guillaume II', 844, 390]]) {
      const { p, cap, ok } = await o(w, h, true, ville, 30); await p.waitForFunction(() => VILLE.rues.toutes.length > 50, null, { timeout: 15000 });
      const vu = await p.evaluate(n => { const r = VILLE.rues.toutes.find(q => q.n === n), S = VILLE.S(); let b = null; for (let d = 0; d < 20 && !b; d++) for (let a = 0; a < 6.3 && !b; a += .4) { const x = r.x + d * Math.cos(a), z = r.z + d * Math.sin(a), c = S.case_(x, z); if (c > 0 && c < 4) b = [x, z]; } VILLE.poser(b[0], b[1], Math.PI); return b; }, rue);
      ok(await p.waitForFunction(n => document.getElementById('rueNom').textContent === n, rue, { timeout: 8000 }).catch(() => 0), 'la plaque ne dit pas ' + rue + ' en ' + vu + ' mais ' + await p.textContent('#rueNom')); await p.waitForTimeout(500);
      const rouge = await p.evaluate(() => { const c = document.getElementById('miniToile'), d = (x, y) => [...c.getContext('2d').getImageData(x, y, 1, 1).data]; return [d(140, 5), d(140, 275)]; }); ok(rouge[0][0] > 190 && rouge[0][1] < 90, 'face au nord, le N n’est pas en haut : ' + JSON.stringify(rouge));
      await cap('rue-' + ville); await p.click('#rue'); await cap('rue-question-' + ville); for (let i = 0; i < 3 && await p.$('#choix button:not([disabled])'); i++) await p.click('#choix button:not([disabled])');
      ok(await p.$('#choix .juste'), 'la rue ne donne pas sa réponse'); await p.click('#suite .gros'); await cap('rue-encore-' + ville); ok(/Ici, on va /.test(await p.textContent('#texte')), 'la rue ne dit pas sa direction'); await p.click('#suite .gros');
      await p.click('#mini'); await p.waitForTimeout(500); await cap('rue-plan-' + ville); ok(await p.locator('#planLieux .conte').count() > 8, 'le grand plan n’a pas les rues qui racontent');
    }
  },
  async plan(o) {
    const { p, cap, ok, E } = await o(820, 1180, true, 'paris', 45);
    await p.click('#mini'); await p.waitForTimeout(700); await cap('plan'); await p.click('#planLieux button:nth-of-type(4)'); await p.click('#suite .gros'); await p.waitForTimeout(3000); ok((await E()).chemin > 1, 'pas de flèches au sol'); await cap('fleches');
    await p.click('#mini'); await p.click('#planLieux button:nth-of-type(6)'); await p.click('#suite .pale'); await p.waitForTimeout(3500); await cap('taxi'); ok((await E()).proche, 'le taxi ne dépose pas devant la porte');
    await p.evaluate(() => { const q = VILLE.etat.portail; VILLE.poser(q.x + 0.3, q.z + 2.8, Math.PI); }); await p.waitForTimeout(1200); await cap('portail'); await p.click('#agir');
    await p.waitForFunction(() => VILLE.etat.ville === 'luxembourg' && VILLE.etat.ecran === 'rue', null, { timeout: 20000 }).catch(() => ok(false, 'le portail ne mène nulle part'));
  },
  async petits(o) {
    for (const [w, h] of [[360, 640], [844, 390]]) {
      const { p, cap, ok } = await o(w, h, true, 'luxembourg', 16, (q, c) => c('accueil-' + w)); await cap('rue-' + w);
      await p.evaluate(() => VILLE.parler(VILLE.etat.donneurs[0])); await p.waitForSelector('#choix button'); await cap('defi-' + w);
      const r = await p.evaluate(() => [...document.querySelectorAll('#choix button')].filter(b => { const q = b.getBoundingClientRect(); return q.left < 0 || q.right > innerWidth + 1 || q.height < 36; }).length); ok(!r, w + ' : un bouton du défi sort de l’écran ou est trop petit'); await p.context().close();
    }
  },
  // les voitures en libre-service : une leçon après l'autre, bien conduite, un doigt (ici, le robot tient les flèches)
  async lecons1(o) {
    const j = await o(390, 844, true, 'luxembourg', 9), { p, ok } = j; await lecons(j, ['arret', 'feu', 'zebre', 'stop', 'velo']);
    // le doigt : pousser le rond roule, le tirer freine ; la pédale freine aussi
    await p.evaluate(() => { document.getElementById('fermer').click(); VILLE.code.libreRoute(); VILLE.poser(...VILLE.code.etat.lieux.distance.voie.a(2)); }); const r = await p.locator('#manche').boundingBox(), x = r.x + r.width / 2, y = r.y + r.height / 2, vit = () => p.evaluate(() => VILLE.etat.vit); await p.mouse.move(x, y); await p.mouse.down(); await p.mouse.move(x, y - 55); await avance(p, 3); const v = await vit(); ok(v > 4, 'le rond ne fait pas rouler : ' + v); await p.mouse.move(x, y + 55); await avance(p, .6); const f = await vit(); ok(f < v - 2.5, 'tirer le rond ne freine pas : ' + v + ' puis ' + f); await p.mouse.move(x, y - 55); await avance(p, 2); await p.mouse.up(); const b = await p.locator('#frein').boundingBox(); await p.mouse.move(b.x + 40, b.y + 40); await p.mouse.down(); await avance(p, 2.2); ok(Math.abs(await vit()) < .1, 'la pédale ne freine pas'); await p.mouse.up();
  },
  async lecons2(o) { await lecons(await o(844, 390, true, 'paris', 14), ['cedez', 'droite', 'trente', 'sens', 'velo', 'distance']); },
  // mal conduit : la voiture s'arrête doucement, avant tout le monde, et l'on peut recommencer
  async fautes(o) {
    const { p, cap, ok } = await o(1024, 768, false, 'luxembourg', 12); await ecole(p);
    for (const [id, attendu] of [['feu', 'feu'], ['zebre', 'zebre'], ['stop', 'stop'], ['droite', 'droite'], ['trente', 'trente'], ['sens', 'sens'], ['velo', 'velo'], ['distance', 'distance']]) {
      await commencer(p, id); await p.evaluate(() => conduit(60, 'vite')); const r = await p.evaluate(() => { const e = VILLE.code.etat, L = e.L, q = L.voie.proj(VILLE.etat.x, VILLE.etat.z); return { d: e.dernier, reste: L.ligne - q.s - 1.9, carte: !document.getElementById('carte').hidden, t: document.getElementById('texte').textContent, v: VILLE.etat.vit, ecartM: e.sc.ecartM }; });
      ok(r.d === attendu && r.carte && r.t && r.v === 0, id + ' mal conduit : ' + JSON.stringify(r)); if (/feu|zebre|stop|droite/.test(id)) ok(r.reste > -3, id + ' : arrêtée trop tard, ' + r.reste.toFixed(1)); if (id === 'distance') ok(r.ecartM > .2, 'la voiture de devant est touchée'); await cap(id);
    }
    await p.click('#suite .gros'); await p.waitForFunction(() => VILLE.code.etat.lecon === 'distance' && !VILLE.code.etat.sc.fini && document.getElementById('voile').classList.contains('parti'), null, { timeout: 15000 }).catch(() => ok(false, 'on ne peut pas recommencer'));
    // rouler librement : le trottoir, trop vite ; puis la faute s'efface
    await p.evaluate(() => { VILLE.code.libreRoute(); }); const n = await p.evaluate(() => VILLE.code.etat.fautes.length); ok(n >= 7, 'les fautes ne sont pas notées : ' + n);
    // les vraies touches, et la pédale
    await p.evaluate(() => { VILLE.poser(...VILLE.code.etat.lieux.distance.voie.a(2)); }); await p.keyboard.down('ArrowUp'); await avance(p, 3); const v = await p.evaluate(() => VILLE.etat.vit); ok(v > 5, 'la flèche ne fait pas rouler : ' + v + ' ' + JSON.stringify(await p.evaluate(() => ({ m: VILLE.code.etat.mode, s: VILLE.code.etat.secours, ouverte: !document.getElementById('carte').hidden, dit: document.getElementById('dit').textContent, voile: document.getElementById('voile').className, pres: VILLE.pres() })))); await p.keyboard.up('ArrowUp'); await p.keyboard.press('KeyF'); ok(await p.evaluate(() => VILLE.code.etat.cl === 'g'), 'F ne met pas le clignotant'); await p.keyboard.down('ArrowDown'); const f = await p.evaluate(() => { let t = 0, bas = 9; for (; t < 5 && VILLE.etat.vit > -.5; t += .05) { VILLE.avance(.05); if (VILLE.etat.vit >= 0) bas = Math.min(bas, VILLE.etat.vit); } return [t, bas]; }); ok(f[1] < .3 && f[0] < 4.5, 'la flèche du bas ne freine pas, puis ne recule pas : ' + f); await p.keyboard.up('ArrowDown');
  },
  // les points : le prix avant, un oui, jamais sous zéro, la caution qui revient, et rien à gagner en faisant des tours
  async regles(o) {      // la ville a ses règles : le rouge, un avertissement, puis un point ; le réglage ; les autres autos s'arrêtent ; les petits sont aidés ; l'heure
    const { p, cap, ok } = await o(390, 844, true, 'paris', 12, null, 9), solde = () => p.evaluate(() => Joueurs.compte(Joueurs.actif().id).solde);
    await p.evaluate(() => { window.FEU = VILLE.code.regles.C.arrivees.filter(a => a.quoi === 'feu' && a.l >= 6 && a.ligne > 45).sort((a, b) => Math.hypot(a.x - VILLE.etat.x, a.z - VILLE.etat.z) - Math.hypot(b.x - VILLE.etat.x, b.z - VILLE.etat.z))[1]; });
    const place = (c, d) => p.evaluate(([c, d]) => { VILLE.avance(8); const C = VILLE.code.regles, a = FEU, e = Math.min(a.l * .24, 2.2), F = [Math.sin(a.cap), Math.cos(a.cap)]; if (!VILLE.etat.enAuto) { VILLE.poser(a.x - F[0] * d - F[1] * e, a.z - F[1] * d + F[0] * e, a.cap); VILLE.monter(); } else VILLE.poser(a.x - F[0] * d - F[1] * e, a.z - F[1] * d + F[0] * e, a.cap); for (let i = 0; i < 400; i++) { const t = VILLE.couleur(a, 0), u = VILLE.couleur(a, 4); if (t === c && u === c) break; VILLE.code.avanceFeux(.25); } return VILLE.couleur(a, 0); }, [c, d]);
    const roule = s => p.evaluate(async s => { const k = new KeyboardEvent('keydown', { code: 'ArrowUp', bubbles: true }); dispatchEvent(k); VILLE.avance(s); dispatchEvent(new KeyboardEvent('keyup', { code: 'ArrowUp' })); VILLE.avance(1.5); return VILLE.code.perdu || ''; }, s);
    ok(await place('rouge', 20) === 'rouge', 'le feu ne passe pas au rouge'); ok(!(await p.isHidden('#tableau')), 'pas de compteur dans la voiture'); await cap('rouge'); await roule(4); ok(await solde() === 9, 'puni la première fois, sans être prévenu'); ok(/première fois/.test(await p.innerText('#dit')), 'pas d’avertissement : ' + await p.innerText('#dit')); await cap('averti');
    await place('rouge', 20); await roule(4); ok(await solde() === 8, 'un feu rouge brûlé devait coûter un point : ' + await solde()); await cap('perdu'); await place('vert', 20); await roule(4); ok(await solde() === 8, 'puni au vert');
    await p.click('#tableau'); await p.waitForSelector('[data-zone=jamais]'); await cap('reglage'); await p.click('[data-zone=jamais]'); await place('rouge', 20); await roule(4); ok(await solde() === 8, 'puni alors que le code est coupé'); ok(await p.evaluate(() => VILLE.code.zone() === 'jamais' && document.getElementById('tableau').classList.contains('repos')), 'le réglage ne tient pas');
    await p.click('#tableau'); await p.click('[data-zone=partout]'); await p.evaluate(() => { const i = document.getElementById('age'); i.value = 5; i.oninput({ target: i }); }); await place('rouge', 18); await p.evaluate(() => { VILLE.code.avanceFeux(0); }); const u = await p.evaluate(() => { dispatchEvent(new KeyboardEvent('keydown', { code: 'ArrowUp', bubbles: true })); VILLE.avance(3); dispatchEvent(new KeyboardEvent('keyup', { code: 'ArrowUp' })); const a = FEU, e = VILLE.etat; return [(e.x - a.x) * Math.sin(a.cap) + (e.z - a.z) * Math.cos(a.cap) + 1.9, VILLE.couleur(a, 0), e.vit]; }); ok(u[0] < .8 || u[1] !== 'rouge', 'à cinq ans, la voiture devait s’arrêter au rouge : ' + u); await cap('petit');
    const autos = await p.evaluate(() => { let brules = 0, vues = new Set(); const C = VILLE.code.regles.C, avant = new Map(); for (let i = 0; i < 500; i++) { VILLE.avance(.1); VILLE.autos().forEach((q, n) => { if (q.r < 0) return; vues.add(n); const a = C.par.get(q.r + ' ' + q.d), s = a && (q.d > 0 ? q.s : a.L - q.s) + 2, k = avant.get(n); if (a && a.quoi === 'feu' && k && k[0] === a && k[1] < a.ligne && s >= a.ligne && VILLE.couleur(a, 0) === 'rouge' && VILLE.couleur(a, -1) === 'rouge') brules++; avant.set(n, a ? [a, s] : null); }); } return [brules, vues.size]; }); ok(!autos[0], autos[0] + ' autos ont brûlé un feu rouge'); ok(autos[1] >= 8, 'peu d’autos dans la rue : ' + autos[1]);
    for (const m of ['jour', 'soir', 'nuit', 'matin']) { await p.click('#heure'); await p.waitForTimeout(500); ok(await p.getAttribute('#heure', 'data-m') === m, 'l’heure ne passe pas à ' + m); if (m !== 'jour') await cap(m); }
  },
  async location(o) {
    const { p, cap, ok } = await o(390, 844, true, 'luxembourg', 10, null, 9), solde = () => p.evaluate(() => Joueurs.compte(Joueurs.actif().id).solde), lignes = () => p.evaluate(() => Joueurs.compte(Joueurs.actif().id).lignes.length), station = () => p.evaluate(() => VILLE.code.station(VILLE.code.etat.st[0])).then(() => p.waitForSelector('#suite button')), clic = t => toucher(p, t), prise = () => p.waitForFunction(() => VILLE.code.pris && VILLE.code.conduit && document.getElementById('voile').classList.contains('parti') && !document.getElementById('carte').hidden, null, { timeout: 15000 });
    const rendre = async () => { await p.evaluate(() => VILLE.code.rendre(VILLE.code.etat.st[1])); if (await bouton(p, 'Je la rends')) await clic('Je la rends'); await p.waitForFunction(() => !VILLE.code.pris); };
    ok(await solde() === 9, 'le joueur du robot n’a pas ses points'); await station(); await cap('station'); await clic('Je conduis'); await cap('gratuit'); await p.click('[data-genre=electrique]'); await prise(); ok(await solde() === 9, 'la première fois n’est pas gratuite'); const n0 = await lignes(); await rendre(); ok(await solde() === 9 && await lignes() === n0, 'rendre une voiture gratuite change le compte');
    await station(); await clic('Je conduis'); await cap('prix'); await p.click('[data-genre=petite]'); await p.waitForSelector('.compte'); await cap('caution'); ok(await solde() === 9, 'des points partent avant le oui'); await clic('Non merci'); ok(await solde() === 9 && !(await p.evaluate(() => VILLE.code.pris)), 'non, c’est non'); await station(); await clic('Je conduis'); await p.click('[data-genre=petite]'); await clic('Oui, je la prends'); await prise(); ok(await solde() === 2, 'prix 2, caution 5 : il devait rester 2, il reste ' + await solde());
    // on ferme la page, voiture dehors : elle attend, la caution aussi
    await p.evaluate(() => dispatchEvent(new Event('pagehide'))); await p.reload(); await p.waitForSelector('#accueil:not([hidden])', { timeout: 15000 }); await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(VU, 'Je repars', { timeout: 20000 }).catch(() => ok(false, 'la voiture laissée dehors est oubliée')); await cap('reprise'); await clic('Je repars'); await p.waitForFunction(() => VILLE.code.conduit && document.getElementById('voile').classList.contains('parti'), null, { timeout: 15000 }); ok(await solde() === 2, 'reprendre la voiture change le compte'); await outiller(p);
    await rendre(); await cap('rendue'); ok(await solde() === 7, 'la caution devait revenir toute entière : ' + await solde());
    // une erreur pas rattrapée garde un point ; la leçon refaite l'efface
    await station(); await clic('Je conduis'); await p.click('[data-genre=petite]'); await clic('Oui, je la prends'); await prise(); ok(await solde() === 0, 'tout confié : il reste ' + await solde()); await commencer(p, 'stop'); await p.evaluate(() => conduit(60, 'vite')); ok(await p.evaluate(() => VILLE.code.etat.fautes.length === 1), 'la faute n’est pas au carnet');
    await p.evaluate(() => VILLE.code.rendre(VILLE.code.etat.st[1])); await p.waitForFunction(VU, 'Je les rattrape'); await cap('rattrape'); await clic('Je la rends'); await p.waitForFunction(() => !VILLE.code.pris); await cap('gardee'); ok(await solde() === 4, 'une erreur garde un point, pas plus : ' + await solde());
    // plus assez de points : jamais de dette, et la voiture-école reste là ; des tours ne rapportent rien
    await station(); await clic('Je conduis'); await p.click('[data-genre=petite]'); await p.waitForSelector('.compte'); await cap('manque'); ok(!(await bouton(p, 'Oui')) && await solde() === 4, 'on peut louer sans avoir assez'); await clic('La voiture-école'); await prise(); for (let i = 0; i < 3; i++) { await rendre(); await p.evaluate(() => VILLE.code.station(VILLE.code.etat.st[0])); await clic('Je conduis'); await p.click('[data-genre=ecole]'); await prise(); } ok(await solde() === 4, 'faire des tours rapporte : ' + await solde());
    // une leçon réussie compte une fois, pas deux
    for (const k of [0, 1]) { await commencer(p, 'cedez'); await p.evaluate(() => conduit(90, 'bien')); if (!k) ok(await p.evaluate(() => VILLE.code.etat.dernier === 'gagne' && !!JSON.parse(localStorage.getItem('ville-v1')).faits['code-cedez']), 'la leçon n’est pas gagnée'); } ok(await p.evaluate(() => Object.keys(JSON.parse(localStorage.getItem('ville-v1')).faits).filter(k => /^code/.test(k)).length === 1), 'une leçon refaite compte deux fois');
  },
  async copilote(o) {
    const { p, cap, ok } = await o(768, 1024, true, 'paris', 5); await p.evaluate(() => VILLE.code.station(VILLE.code.etat.st[0])); await p.waitForSelector('#suite button'); await p.click('#suite .gros'); await p.waitForFunction(() => VILLE.code.conduit === 'copilote' && document.getElementById('voile').classList.contains('parti'), null, { timeout: 15000 });
    const attend = () => p.evaluate(() => { for (let t = 0; t < 40 && !(VILLE.code.etat.B.o.demande && VILLE.code.etat.B.o.v < .4) && !VILLE.code.etat.B.o.fini; t += .1) VILLE.avance(.1); return VILLE.code.etat.B.o.demande; }); let bravo = 0;
    for (let i = 0; i < 24; i++) { const q = await attend(); if (!q) break; if (q === 'pieton') { await p.waitForTimeout(400); await avance(p, .5); ok(await p.evaluate(() => { const a = VILLE.code.etat.acteur; return a && Math.hypot(a[0] - VILLE.etat.x, a[1] - VILLE.etat.z) < 11; }), 'personne à voir devant la voiture'); } if (i < 4) await cap('voit-' + i + '-' + q); if (!i) { await p.click('#mots [data-mot=vert]'); ok(await p.evaluate(() => VILLE.code.etat.B.o.demande === 'rouge'), 'une erreur fait avancer la voiture'); } await p.click('#mots [data-mot=' + q + ']'); bravo++; } ok(bravo >= 4 && await p.evaluate(() => VILLE.code.etat.B.o.fini && !document.getElementById('carte').hidden), 'la balade ne finit pas : ' + bravo); await cap('arrivee'); await p.click('#suite .pale'); await p.waitForTimeout(400); ok(await p.evaluate(() => !VILLE.etat.enAuto && !VILLE.code.conduit), 'on ne descend pas');
    // les questions du code : cinq, avec une réponse expliquée
    await p.evaluate(() => VILLE.code.questions()); for (let i = 0; i < 5; i++) { await p.waitForSelector('#choix button:not([disabled])'); if (!i) await cap('question'); await p.click('#choix button'); if (await bouton(p, 'Valider')) await p.click('#suite button'); await p.waitForSelector('#choix .juste'); if (!i) await cap('reponse'); await p.click('#suite button'); } ok(await bouton(p, 'Encore cinq'), 'la série ne finit pas');
  }
};
// ---- conduire : le robot tient les vraies touches du jeu et fait vivre la ville par petits pas
const VU = t => [...document.querySelectorAll('#carte button')].some(b => b.textContent.includes(t)), bouton = (p, t) => p.evaluate(VU, t), toucher = async (p, t) => { await p.waitForFunction(VU, t, { timeout: 15000 }); await p.evaluate(t => [...document.querySelectorAll('#carte button')].find(b => b.textContent.includes(t)).click(), t); };      // en français, même quand l'écran est en anglais
const outiller = p => p.evaluate(() => { const T = (c, o) => dispatchEvent(new KeyboardEvent(o ? 'keydown' : 'keyup', { code: c })), C = () => VILLE.code.etat, ferme = () => document.getElementById('carte').hidden; window.conduit = (max, sorte, arret) => {
  for (let t = 0; t < max; t += .05) { const e = C(), s = e.sc, L = e.L; if (!ferme() || !s || arret && arret(e)) break; const v = VILLE.etat.vit, q = L.voie.proj(VILLE.etat.x, VILLE.etat.z), reste = L.ligne - q.s - 1.9; let but = sorte === 'vite' ? 99 : 8.5, li = null;
    if (e.mode === 'frein') but = s.b && s.b.t > .7 ? 0 : 99; else if (sorte !== 'vite') { const id = L.id; if (id === 'feu' && s.feu !== 'vert' || id === 'stop' && !(s.arrete && s.autre.passe) || (id === 'cedez' || id === 'droite') && !s.autre.passe || id === 'zebre' && (s.pieton.la || !s.pieton.part)) li = reste; if (id === 'trente' && reste < 25) but = 7; if (id === 'sens' && reste < 30 && e.cl !== L.cl) VILLE.code.clignote(L.cl); if (id === 'distance') but = Math.max(0, ((s.ecartM || 9) - 3) / 2.1); if (id === 'velo' && s.velo.s - q.s < 27 && s.velo.s - q.s > 0 && e.cl !== 'g') VILLE.code.clignote('g'); }
    if (li !== null) but = Math.min(but, li > .7 ? Math.sqrt(4.6 * Math.max(0, li - .6)) : 0); T('ArrowUp', v < but - .2); T('ArrowDown', but !== 99 && (v > but + .35 || but === 0 && v > 0)); VILLE.avance(.05); VILLE.bougerFoule(.05); const w = VILLE.etat; if (w.vit > 2) for (const g of VILLE.foule.gens) if (g.la) window.PRES = Math.min(window.PRES === undefined ? 99 : PRES, Math.hypot(g.x - w.x, g.z - w.z)); } T('ArrowUp', 0); T('ArrowDown', 0); }; });
async function ecole(p) { await outiller(p); await p.evaluate(() => VILLE.code.prendre(VILLE.code.etat.st[0], 'ecole', { prix: 0, gage: 0 })); await p.waitForFunction(() => VILLE.code.conduit && document.getElementById('voile').classList.contains('parti') && !document.getElementById('carte').hidden, null, { timeout: 15000 }); }
async function commencer(p, id) { await outiller(p); await p.evaluate(i => VILLE.code.lecon(i), id); await p.click('#choix [data-pari="1"]'); await p.waitForFunction(i => VILLE.code.etat.lecon === i && !VILLE.code.etat.sc.fini && document.getElementById('voile').classList.contains('parti'), id, { timeout: 15000 }); }
async function lecons({ p, cap, ok }, liste) {
  await ecole(p); await p.evaluate(() => VILLE.code.programme()); await cap('programme'); ok(await p.locator('[data-lecon]').count() === 10, 'dix leçons, toujours ouvertes');
  for (const id of liste) { await commencer(p, id); await p.evaluate(() => conduit(4, 'bien')); await cap(id + '-1'); await p.evaluate(i => conduit(60, 'bien', e => { const s = e.L.voie.proj(VILLE.etat.x, VILLE.etat.z).s; return i === 'arret' ? e.sc.b : i === 'velo' ? Math.abs(e.sc.velo.s - s) < 1 : s > e.L.ligne - 7; }), id); await cap(id + '-2'); await p.evaluate(() => conduit(120, 'bien'));
    if (id === 'arret') { await p.click('#suite .gros'); await p.waitForFunction(() => VILLE.code.etat.sc && VILLE.code.etat.sc.k === 1 && document.getElementById('voile').classList.contains('parti'), null, { timeout: 15000 }); await p.evaluate(() => conduit(60, 'bien')); const m = await p.evaluate(() => [...document.querySelectorAll('.barres b')].map(b => parseFloat(b.textContent.replace(',', '.')))); ok(m.length === 2 && Math.abs(m[1] / m[0] - 4) < .7, 'freiner : quatre fois plus long ? ' + m); }
    const r = await p.evaluate(() => [VILLE.code.etat.dernier, document.getElementById('carte').hidden, document.getElementById('texte').textContent]); ok(r[0] === 'gagne' && !r[1] && r[2], id + ' bien conduit : ' + r); const pres = await p.evaluate(() => { const v = window.PRES; window.PRES = 99; return v; }); ok(pres > 1.3, id + ' : quelqu’un de la foule est passé à ' + pres + ' m de la voiture'); if (process.argv.includes('--foule')) console.log(id, pres); await cap(id + '-3'); }
}

const avance = (p, s) => p.evaluate(n => VILLE.avance(n), s);      // le jeu vit s secondes sans rien dessiner : le robot n'attend pas la carte graphique
(async () => {
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const une = async nom => {
    const ouvertes = [];
    const ok = (v, t) => { if (!v) { soucis.push(nom); console.log('  ! ' + nom + ' : ' + t); } return v; };
    const o = async (w, h, tactile, ville, age, avant, points) => {
      const c = await b.newContext({ viewport: { width: w, height: h }, hasTouch: tactile, isMobile: tactile }), p = await c.newPage(); let n = 0; ouvertes.push(c);
      p.on('pageerror', e => n++ < 2 && ok(false, 'erreur : ' + e.message)); p.on('response', r => r.status() >= 400 && r.url().startsWith(new URL(URL0).origin) && ok(false, r.status() + ' ' + r.url()));
      const cap = k => CAPT ? p.screenshot({ path: CAPT + '/' + nom + '-' + k + '.png' }) : null;
      const E = () => p.evaluate(() => { const e = VILLE.etat; return { x: e.x, z: e.z, proche: e.proche, chemin: e.chemin, enAuto: e.enAuto, course: !!e.course, reste: e.course && e.course.reste }; });
      if (points) { await p.goto(new URL('../joueurs/', URL0).href); await p.evaluate(([a, n]) => { const j = Joueurs.creer({ nom: 'Robot', perso: 'renard', couleur: Joueurs.COULEURS[0], age: a }); Joueurs.choisir(j.id); Joueurs.mouvement(j.id, n, 'cadeau', 'Essai'); }, [age, points]); }
      await p.goto(URL0 + '?ville=' + ville + (CAPT ? '' : '&essai')); await p.waitForSelector('#accueil:not([hidden])', { timeout: 15000 }); await p.evaluate(a => { const i = document.getElementById('age'); i.value = a; i.oninput({ target: i }); }, age);
      if (avant) { await p.waitForTimeout(800); await avant(p, cap); }
      await p.click('#villes .gros:not(.pale)'); await p.waitForFunction(() => VILLE.etat.ecran === 'rue', null, { timeout: 20000 }); await p.waitForTimeout(/lecons|fautes|location|copilote|regles/.test(nom) ? 600 : 3500); await p.waitForFunction(() => VILLE.code.etat.st.length > 2, null, { timeout: 15000 }); return { p, cap, ok, E };
    };
    try { await PARTIES[nom](o); console.log(nom + ' : jouée'); } catch (e) { ok(false, e.message.split('\n')[0]); }
    for (const c of ouvertes) await c.close().catch(() => 0);      // une ville fermée ne dessine plus
  };
  const file = VOULUES.slice(), suite = async () => { while (file.length) await une(file.shift()); };
  await Promise.all([suite(), suite()]); await b.close(); console.log(soucis.length ? soucis.length + ' souci(s).' : 'Aucun souci.'); process.exit(soucis.length ? 1 : 0);
})();
