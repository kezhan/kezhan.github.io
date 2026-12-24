/* Tout ce qui n'est pas « jouer une mission » : les doigts (tremblement, appui long, glissé, pincement, trois doigts),
 * les suites qui arrivent trop tard, la sauvegarde abîmée, le rechargement, le mouvement réduit, le son coupé,
 * l'absence de voix, de WebGL ou du paquet de cartes, l'onglet caché, le changement de taille.
 *
 *   node outils/essai-divers.js [un mot pour ne lancer que les essais dont le nom le contient]
 */
const { ouvrir, accueil, pause, BASE } = require('./commun.js');
const filtre = process.argv[2] || '';
const rates = [];
let courant = '';
const verifie = (ok, quoi) => { console.log((ok ? '  ✓ ' : '  ✗ ') + quoi); if (!ok) rates.push(courant + ' : ' + quoi); };
const etat = page => page.evaluate(() => __globe.etat());
const vue = page => page.evaluate(() => { const v = __globe.monde.vue; return { lat: v.lat, lon: v.lon, zoom: v.zoom, cx: v.cx, cy: v.cy, r: v.rayonPx, vLon: v.vLon }; });
const bulle = page => page.evaluate(() => document.getElementById('bulle').hidden ? '' : document.getElementById('bTexte').textContent);
/* un point du globe où la réponse à « touche la terre » (4 ans, mission 1) est bonne */
const pointTerre = page => page.evaluate(() => { const m = __globe.monde, v = m.vue; for (let r = 0; r < 0.8; r += 0.08) for (let a = 0; a < 6.3; a += 0.4) { const x = v.cx + Math.cos(a) * r * v.rayonPx, y = v.cy + Math.sin(a) * r * v.rayonPx, h = m.viser(x, y); if (!h.dehors && !h.animal && m.lieu(h.lat, h.lon) < 10 && m.lieu(h.lat + 2, h.lon) < 10 && m.lieu(h.lat - 2, h.lon + 2) < 10 && document.elementFromPoint(x, y).id === 'toile') return [x, y]; } return null; });

const essais = {
  async 'un pays enclavé : le Lesotho n’est pas l’Afrique du Sud'() {
    const { nav, page, doigts, soucis } = await ouvrir(1180, 820);
    await accueil(page, '?q=2&age=7&m=4'); await pause(1500);
    const reponse = async (lat, lon) => {
      await page.evaluate(([la, lo]) => __globe.monde.voir(la, lo, 0.1, 2.2), [lat, lon]); await pause(700);
      const p = await page.evaluate(([la, lo]) => { const e = __globe.monde.ecran(la, lo, 1); return [e.x, e.y]; }, [lat, lon]);
      await doigts.toucher(p[0], p[1]); await pause(500);
      const t = await bulle(page); await pause(2500); return t;
    };
    const l = await reponse(-29.6, 28.2), a = await reponse(-28.5, 23.5);
    verifie(/Lesotho/.test(l) && !/Afrique du Sud/.test(l), 'toucher le Lesotho : « ' + l + ' »');
    verifie(/Afrique du Sud/.test(a), 'toucher l’Afrique du Sud : « ' + a + ' »');
    verifie(!soucis.length, 'aucune erreur (' + soucis.join(' ; ') + ')');
    await nav.close();
  },
  async 'doigts : un toucher qui tremble, un appui long, un glissé'() {
    const { nav, page, doigts, soucis } = await ouvrir(1180, 820);
    await accueil(page, '?q=2&age=4&m=1'); await pause(1500);
    let p = await pointTerre(page);
    await doigts.toucher(p[0], p[1], { tremble: 5 }); await pause(300);
    verifie((await etat(page)).bloque, 'un doigt qui tremble de 5 points compte comme un toucher');
    await accueil(page, '?q=2&age=4&m=1'); await pause(1500);
    p = await pointTerre(page);
    await doigts.toucher(p[0], p[1], { duree: 1500 }); await pause(300);
    verifie((await etat(page)).bloque, 'un appui long (1,5 s) compte comme un toucher');
    await accueil(page, '?q=2&age=4&m=1'); await pause(1500);
    p = await pointTerre(page);
    const v0 = await vue(page);
    await doigts.poser([[p[0], p[1]]]); for (let i = 1; i <= 10; i++) { await pause(16); await doigts.bouger([[p[0] - 12 * i, p[1]]]); }
    await pause(400); const v1 = await vue(page);
    await doigts.lever(); await pause(1200);
    const v2 = await vue(page), e = await etat(page);
    verifie(Math.abs(v1.lon - v0.lon) > 10, 'glisser fait tourner le globe (' + (v1.lon - v0.lon).toFixed(1) + '°)');
    verifie(!e.bloque && e.erreurs === 0 && !(await bulle(page)), 'un glissé n’est pas pris pour une réponse');
    verifie(Math.abs(v2.lon - v1.lon) < 1, 'doigt arrêté puis levé : le globe ne repart pas (' + (v2.lon - v1.lon).toFixed(2) + '°)');
    await page.evaluate(() => { window.__t = []; for (const t of ['pointermove', 'pointerup']) document.getElementById('toile').addEventListener(t, e => __t.push(e.timeStamp), true); });
    await doigts.poser([[p[0] - 120, p[1]]]); for (let i = 1; i <= 6; i++) { await doigts.bouger([[p[0] - 120 + 20 * i, p[1]]]); } await doigts.lever();
    await pause(150); const v3 = await vue(page); await pause(1500); const v4 = await vue(page);
    const t = await page.evaluate(() => window.__t), ecart = t[t.length - 1] - t[t.length - 2];
    if (ecart < 90) verifie(Math.abs(v4.lon - v3.lon) > 0.5, 'un coup de doigt vif : le globe continue sur sa lancée (' + (v4.lon - v3.lon).toFixed(1) + '°)');
    else console.log('  (machine trop lente pour imiter un coup de doigt vif : ' + Math.round(ecart) + ' ms entre le dernier mouvement et le lever — non vérifié)');
    verifie(!soucis.length, 'aucune erreur (' + soucis.join(' ; ') + ')');
    await nav.close();
  },
  async 'doigts : pincement à deux doigts, trois doigts'() {
    for (const [L, H, age] of [[1180, 820, 7], [390, 844, 7], [1180, 820, 4]]) {
      const { nav, page, doigts, soucis } = await ouvrir(L, H);
      await accueil(page, '?q=2&age=' + age + '&m=1'); await pause(1500);
      const v0 = await vue(page);
      await doigts.pincer(v0.cx, v0.cy, 80, 260); await pause(400);
      const v1 = await vue(page), e1 = await etat(page);
      verifie(v1.zoom > v0.zoom * 1.4, L + '×' + H + ', ' + age + ' ans : écarter deux doigts rapproche le globe (×' + (v1.zoom / v0.zoom).toFixed(2) + ')');
      verifie(!e1.bloque && e1.erreurs === 0 && !(await bulle(page)), 'un pincement n’est pas pris pour une réponse');
      verifie(Math.abs(v1.lon - v0.lon) < 2 && Math.abs(v1.lat - v0.lat) < 2, 'le globe ne tourne pas pendant le pincement');
      await doigts.pincer(v0.cx, v0.cy, 260, 60); await pause(400);
      const v2 = await vue(page);
      verifie(v2.zoom < v1.zoom * 0.7 && v2.zoom >= 1, 'rapprocher deux doigts l’éloigne (zoom ' + v2.zoom.toFixed(2) + ')');
      // deux doigts posés, l'un se lève, l'autre continue : le globe tourne sans sursaut, et rien n'est « touché »
      await doigts.poser([[v0.cx - 60, v0.cy], [v0.cx + 60, v0.cy]]); await pause(60);
      await doigts.bouger([[v0.cx - 80, v0.cy], [v0.cx + 80, v0.cy]]); await pause(60);
      await doigts.lever([[v0.cx + 80, v0.cy, 2]]); await pause(100);      // le doigt de droite se lève, celui de gauche reste
      const va = await vue(page);
      for (let i = 1; i <= 6; i++) { await pause(16); await doigts.bouger([[v0.cx - 80 - 10 * i, v0.cy, 1]]); }
      await pause(200); const vb = await vue(page);
      await doigts.lever(); await pause(500);
      const e2 = await etat(page);
      verifie(Math.abs(vb.lon - va.lon) > 3 && Math.abs(vb.lon - va.lon) < 40, 'après un pincement, le doigt qui reste fait tourner le globe sans sursaut (' + (vb.lon - va.lon).toFixed(1) + '°)');
      verifie(!e2.bloque && e2.erreurs === 0, 'lever les doigts après un pincement ne répond pas à la place de l’enfant');
      // trois doigts (une paume) : rien ne casse
      await doigts.poser([[v0.cx - 60, v0.cy], [v0.cx + 60, v0.cy], [v0.cx, v0.cy + 70]]); await pause(60);
      await doigts.bouger([[v0.cx - 90, v0.cy], [v0.cx + 90, v0.cy], [v0.cx, v0.cy + 90]]); await pause(60); await doigts.lever(); await pause(400);
      const e3 = await etat(page), v3 = await vue(page);
      verifie(!e3.bloque && e3.erreurs === 0 && isFinite(v3.zoom) && isFinite(v3.lon), 'trois doigts posés ensemble : rien ne casse');
      // et le jeu répond encore à un doigt
      await doigts.glisser(v0.cx, v0.cy, v0.cx - 80, v0.cy, 6); await pause(300);
      verifie(Math.abs((await vue(page)).lon - v3.lon) > 3, 'ensuite, un doigt fait encore tourner le globe');
      verifie(!soucis.length, 'aucune erreur (' + soucis.join(' ; ') + ')');
      await nav.close();
    }
  },
  async 'suites tardives : quitter pendant le vol de l’avion'() {
    const { nav, page, doigts, soucis } = await ouvrir(1180, 820);
    await accueil(page, '?q=2&age=4&m=1'); await pause(1500);
    let p = await pointTerre(page);
    await doigts.toucher(p[0], p[1]); await pause(250);
    verifie((await etat(page)).bloque, 'bonne réponse donnée');
    await page.tap('#maison'); await pause(300);
    await page.tap('.age[data-age="4"]'); await pause(7000);
    let e = await etat(page);
    verifie(e.ecran === 'jeu' && !e.bloque && Object.keys(e.fait[4]).length === 0 && await page.evaluate(() => document.getElementById('tampon').hidden), 'revenir à l’accueil pendant le vol puis rejouer : la mission n’est pas réussie toute seule');
    p = await pointTerre(page); await doigts.toucher(p[0], p[1]); await pause(250);
    await page.tap('#bPasseport'); await pause(300); await page.tap('#pPages li:nth-child(1) button'); await pause(7000);
    e = await etat(page);
    verifie(!e.bloque && Object.keys(e.fait[4]).length === 0, 'rouvrir la mission par le passeport pendant le vol : pas de réussite fantôme');
    // 7 ans : quitter pendant qu'une question s'ouvre
    await accueil(page, '?q=2&age=7&m=6'); await pause(300);
    await page.tap('#maison'); await pause(2500);
    verifie(await page.evaluate(() => document.getElementById('quiz').hidden && document.body.dataset.ecran === 'accueil'), 'quitter avant l’ouverture d’une question : elle ne s’ouvre pas sur l’accueil');
    await accueil(page, '?q=2&age=7&m=6'); await page.waitForSelector('#quiz:not([hidden])'); await pause(600);
    verifie(await page.evaluate(() => { const r = document.getElementById('maison').getBoundingClientRect(); const t = document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2); return !!t && !!t.closest('#maison'); }), 'pendant une question, le bouton maison reste accessible');
    await page.tap('#maison'); await pause(400);
    verifie((await etat(page)).ecran === 'accueil', 'et il ramène à l’accueil');
    verifie(!soucis.length, 'aucune erreur (' + soucis.join(' ; ') + ')');
    await nav.close();
  },
  async 'sauvegarde abîmée'() {
    for (const v of ['null', '{', '[]', '5', '"x"', '{"fait":5}', '{"fait":{"4":"x","7":[1,2]}}', '{"fait":{"4":{"inconnue":1,"terre":1}},"muet":"oui"}', '{"fait":null,"muet":0}']) {
      const { nav, page, doigts, soucis } = await ouvrir(1024, 768, { avant: 'try { localStorage.setItem("jeu-3d-globe", ' + JSON.stringify(v) + '); } catch (e) {}' });
      await accueil(page, '?q=2');
      await page.tap('.age[data-age="4"]'); await pause(1500);
      const e = await etat(page);
      const p = await pointTerre(page); if (e.iMission === 0 && p) { await doigts.toucher(p[0], p[1]); await pause(400); }
      verifie(e.ecran === 'jeu' && !soucis.length, 'sauvegarde ' + v + ' : le jeu démarre (mission ' + (e.iMission + 1) + ') ' + soucis.join(' ; '));
      await nav.close();
    }
  },
  async 'rechargement en cours de mission'() {
    const { nav, page, doigts, soucis } = await ouvrir(1024, 768);
    await accueil(page, '?q=2'); await page.tap('.age[data-age="7"]'); await pause(1500);
    // première étape de la mission 1 (l'Afrique est au milieu), puis on recharge au milieu de la mission
    const v = await vue(page); await doigts.toucher(v.cx, v.cy + v.r * 0.2); await page.waitForSelector('#bSuite:not([hidden])', { timeout: 20000 }); await page.tap('#bSuite'); await pause(500);
    verifie((await etat(page)).iEtape === 1, 'étape 2 de la mission 1 atteinte');
    await accueil(page, '?q=2');
    verifie(await page.evaluate(() => document.getElementById('ou7').textContent === ''), 'après rechargement : aucun tampon annoncé pour une mission inachevée');
    await page.tap('.age[data-age="7"]'); await pause(1200);
    let e = await etat(page);
    verifie(e.iMission === 0 && e.iEtape === 0 && !e.bloque, 'la mission inachevée reprend à son début');
    // on finit une mission de 4 ans, on recharge : elle est gardée et on reprend à la suivante
    await accueil(page, '?q=2&age=4&m=1'); await pause(1500);
    const p = await pointTerre(page); await doigts.toucher(p[0], p[1]); await page.waitForSelector('#tampon:not([hidden])', { timeout: 20000 });
    await accueil(page, '?q=2');
    verifie(await page.evaluate(() => /^1\s\/\s10\stampons$/.test(document.getElementById('ou4').textContent)), 'tampon gardé après rechargement (« ' + await page.evaluate(() => document.getElementById('ou4').textContent) + ' »)');
    await page.tap('.age[data-age="4"]'); await pause(1200); e = await etat(page);
    verifie(e.iMission === 1, 'on reprend à la mission 2');
    verifie(!soucis.length, 'aucune erreur (' + soucis.join(' ; ') + ')');
    await nav.close();
  },
  async 'mouvement réduit'() {
    const { nav, page, doigts, soucis } = await ouvrir(1180, 820, { calme: true });
    await accueil(page, '?q=2&age=4&m=1'); await pause(1500);
    const r0 = await page.evaluate(() => __globe.monde.rendues); await pause(2000);
    const r1 = await page.evaluate(() => __globe.monde.rendues);
    verifie(r1 - r0 === 0, 'rien ne bouge : aucune image redessinée en 2 s (' + (r1 - r0) + ')');
    const v0 = await vue(page);
    await doigts.glisser(v0.cx, v0.cy, v0.cx - 100, v0.cy, 6); await pause(300);
    const r2 = await page.evaluate(() => __globe.monde.rendues), v1 = await vue(page);
    verifie(r2 > r1 && Math.abs(v1.lon - v0.lon) > 5, 'glisser redessine et fait tourner le globe');
    await pause(1000); verifie(Math.abs((await vue(page)).lon - v1.lon) < 0.01, 'pas d’élan après le glissé');
    const p = await pointTerre(page); await doigts.toucher(p[0], p[1]);
    await page.waitForSelector('#tampon:not([hidden])', { timeout: 8000 }).catch(() => {});
    verifie(await page.evaluate(() => !document.getElementById('tampon').hidden), 'la mission se termine (sans attendre de longs mouvements)');
    await page.tap('#tSuite'); await pause(800);
    verifie((await etat(page)).iMission === 1, 'mission suivante lancée');
    verifie(!soucis.length, 'aucune erreur (' + soucis.join(' ; ') + ')');
    await nav.close();
  },
  async 'son coupé, voix absente ou capricieuse'() {
    const espion = 'window.__dit = 0; if (window.speechSynthesis) { const s = speechSynthesis.speak.bind(speechSynthesis); speechSynthesis.speak = u => { window.__dit++; return s(u); }; }';
    let o = await ouvrir(1024, 768, { avant: espion });
    await accueil(o.page, '?q=2'); await o.page.tap('.age[data-age="4"]'); await pause(1200);
    verifie(await o.page.evaluate(() => window.__dit) > 0, '4 ans : la consigne est lue à voix haute');
    await o.page.tap('#son'); await pause(200);
    const avant = await o.page.evaluate(() => window.__dit);
    verifie(await o.page.evaluate(() => JSON.parse(localStorage.getItem('jeu-3d-globe')).muet === true && document.getElementById('son').getAttribute('aria-pressed') === 'true'), 'le bouton coupe le son et c’est gardé');
    await o.page.tap('#redire'); await o.page.tap('#bAide'); await pause(500);
    verifie(await o.page.evaluate(() => window.__dit) === avant, 'son coupé : plus aucune voix');
    verifie(await bulle(o.page) !== '', 'son coupé : l’aide reste écrite');
    await accueil(o.page, '?q=2');
    verifie(await o.page.evaluate(() => document.getElementById('son').getAttribute('aria-pressed') === 'true'), 'son toujours coupé après rechargement');
    verifie(!o.soucis.length, 'aucune erreur (' + o.soucis.join(' ; ') + ')'); await o.nav.close();
    for (const [nom, avant2] of [['sans synthèse vocale', 'try { Object.defineProperty(window, "speechSynthesis", { value: undefined, configurable: true }); } catch (e) {} window.SpeechSynthesisUtterance = undefined;'],
      ['avec une voix qui plante', 'try { speechSynthesis.speak = () => { throw new Error("voix en panne"); }; } catch (e) {}'],
      ['sans Web Audio', 'window.AudioContext = undefined; window.webkitAudioContext = undefined;']]) {
      o = await ouvrir(1024, 768, { avant: avant2 });
      await accueil(o.page, '?q=2&age=4&m=1'); await pause(1500);
      const p = await pointTerre(o.page); await o.doigts.toucher(p[0], p[1] ); await o.page.waitForSelector('#tampon:not([hidden])', { timeout: 20000 }).catch(() => {});
      await o.page.tap('#redire', { force: true }).catch(() => {});
      verifie(await o.page.evaluate(() => !document.getElementById('tampon').hidden) && !o.soucis.length, nom + ' : la mission se joue et le texte reste écrit ' + o.soucis.join(' ; '));
      await o.nav.close();
    }
  },
  async 'sans WebGL, contexte perdu'() {
    let o = await ouvrir(1024, 768);
    await o.page.goto(BASE + '?sansgl=1'); await pause(800);
    verifie(await o.page.evaluate(() => document.body.dataset.ecran === 'sansgl' && !document.getElementById('sansgl').hidden && document.querySelector('#sansgl a').getAttribute('href') === '../jeux/'), '?sansgl : le message s’affiche avec le lien de retour');
    await o.nav.close();
    o = await ouvrir(1024, 768, { avant: 'const g = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t, ...a) { return /webgl/.test(t) ? null : g.call(this, t, ...a); };' });
    await o.page.goto(BASE); await pause(1500);
    verifie(await o.page.evaluate(() => document.body.dataset.ecran === 'sansgl' && document.getElementById('charge').hidden), 'navigateur sans WebGL : message, pas d’écran de chargement figé');
    verifie(!o.soucis.length, 'aucune erreur (' + o.soucis.join(' ; ') + ')'); await o.nav.close();
    o = await ouvrir(1024, 768);
    await accueil(o.page, '?q=2&age=7&m=1'); await pause(800);
    await o.page.evaluate(() => { __globe.monde.rendu.getContext().getExtension('WEBGL_lose_context').loseContext(); }); await pause(800);
    verifie(await o.page.evaluate(() => document.body.dataset.ecran === 'sansgl' && document.getElementById('hud').hidden), 'contexte WebGL perdu en cours de jeu : message propre');
    await o.nav.close();
  },
  async 'paquet de cartes absent'() {
    const o = await ouvrir(1024, 768, { tolere: /cartes\/paquet\.js/ });
    await o.page.route('**/cartes/paquet.js', r => r.abort());
    await accueil(o.page, '?q=2&age=4&m=1'); await pause(1500);
    const p = await pointTerre(o.page); await o.doigts.toucher(p[0], p[1]); await o.page.waitForSelector('#tampon:not([hidden])', { timeout: 20000 }).catch(() => {});
    verifie(await o.page.evaluate(() => !document.getElementById('tampon').hidden && document.getElementById('tPaquet').hidden && !/paquet/.test(document.getElementById('tTexte').textContent)), 'sans ../cartes/paquet.js : la mission se termine, sans annoncer de paquet');
    verifie(await o.page.evaluate(() => JSON.parse(localStorage.getItem('jeu-3d-globe')).fait[4].terre === 1), 'et le tampon est gardé');
    verifie(!o.soucis.filter(s => !/ERR_FAILED/.test(s)).length, 'aucune erreur de script (' + o.soucis.join(' ; ') + ')');
    await o.nav.close();
  },
  async 'onglet caché, décor au ralenti, changement de taille'() {
    const { nav, page, doigts, soucis } = await ouvrir(1180, 820);
    await accueil(page, '?q=2');
    const compter = async ms => page.evaluate(ms2 => new Promise(ok => { const r0 = __globe.monde.rendues; let n = 0; const t0 = performance.now(); const f = t => { n++; if (t - t0 < ms2) requestAnimationFrame(f); else ok([__globe.monde.rendues - r0, n]); }; requestAnimationFrame(f); }), ms);
    let [r, n] = await compter(2500);
    verifie(r > 2 && r < n * 0.7, 'accueil : le globe en décor n’est dessiné qu’une image sur deux (' + r + ' sur ' + n + ')');
    await page.tap('.age[data-age="7"]'); await pause(800);
    [r, n] = await compter(2500);
    verifie(r >= n * 0.85, 'en jeu : toutes les images (' + r + ' sur ' + n + ')');
    await page.evaluate(() => { Object.defineProperty(document, 'hidden', { get: () => true, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); });
    await pause(300); const a = await page.evaluate(() => __globe.monde.rendues); await pause(1500); const b = await page.evaluate(() => __globe.monde.rendues);
    verifie(a === b, 'onglet caché : plus aucune image dessinée (' + (b - a) + ')');
    await page.evaluate(() => { Object.defineProperty(document, 'hidden', { get: () => false, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); });
    await pause(1200); verifie(await page.evaluate(() => __globe.monde.rendues) > b, 'onglet revenu : le rendu reprend');
    for (const [L, H] of [[820, 1180], [390, 844], [844, 390], [1180, 820]]) {
      await page.setViewportSize({ width: L, height: H }); await pause(700);
      const v = await vue(page);
      const dehors = await page.evaluate(() => [...document.querySelectorAll('#hud button, #barre > *')].filter(e => !e.closest('[hidden]') && e.getBoundingClientRect().width).filter(e => { const q = e.getBoundingClientRect(); return q.left < -1 || q.top < -1 || q.right > innerWidth + 1 || q.bottom > innerHeight + 1; }).map(e => e.id));
      verifie(Math.abs(v.cx - L / 2) < 1 && v.cy > H * 0.3 && v.cy < H * 0.7 && v.r * 2 <= Math.min(L, H) && !dehors.length, 'tablette tournée en ' + L + '×' + H + ' : le globe se recadre, rien ne sort (' + dehors + ')');
    }
    const v = await vue(page); await doigts.glisser(v.cx, v.cy, v.cx - 80, v.cy, 6); await pause(300);
    verifie(Math.abs((await vue(page)).lon - v.lon) > 3, 'après les changements de taille, le doigt fait toujours tourner le globe');
    verifie(!soucis.length, 'aucune erreur (' + soucis.join(' ; ') + ')');
    await nav.close();
  },
  async 'clavier, liens, passeport'() {
    const { nav, page, soucis } = await ouvrir(1180, 820, { toucher: false });
    await accueil(page, '?q=2');
    verifie(await page.evaluate(() => document.getElementById('retour').getAttribute('href') === '../jeux/' && !!document.querySelector('script[src="../cartes/paquet.js"]')), 'lien de retour ../jeux/ et appel à ../cartes/paquet.js présents');
    await page.click('.age[data-age="7"]'); await pause(1500);
    const v0 = await vue(page); await page.keyboard.press('ArrowLeft'); await pause(600);
    verifie(Math.abs((await vue(page)).lon - v0.lon) > 2, 'flèches : le globe tourne');
    await page.keyboard.press('+'); await pause(200); verifie((await vue(page)).zoom > v0.zoom, 'touche + : on s’approche');
    await page.click('#bPasseport'); await pause(300);
    const n = await page.evaluate(() => [document.querySelectorAll('#pPages li').length, document.querySelectorAll('#pPages li.ferme').length]);
    verifie(n[0] === 11 && n[1] === 10, 'passeport : 11 missions, 10 encore fermées');
    await page.click('#pPages li:nth-child(5) button'); await pause(300);
    verifie(await page.evaluate(() => !document.getElementById('passeport').hidden && /précédentes/.test(document.getElementById('pLecture').textContent)), 'une mission fermée ne s’ouvre pas et dit pourquoi');
    await page.keyboard.press('Escape'); await pause(200);
    verifie(await page.evaluate(() => document.getElementById('passeport').hidden), 'Échap ferme le passeport');
    verifie(!soucis.length, 'aucune erreur (' + soucis.join(' ; ') + ')');
    await nav.close();
  }
};

(async () => {
  for (const nom of Object.keys(essais)) {
    if (filtre && !nom.includes(filtre)) continue;
    courant = nom; console.log(nom);
    try { await essais[nom](); } catch (e) { verifie(false, 'l’essai s’est arrêté : ' + String(e.message || e).split('\n')[0]); }
  }
  console.log(rates.length ? 'ÉCHEC — ' + rates.length + ' vérification(s) ratée(s) :\n  ' + rates.join('\n  ') : 'RÉUSSI — essais divers');
  process.exit(rates.length ? 1 : 0);
})();
