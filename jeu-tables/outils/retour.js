// node jeu-tables/outils/retour.js [DOSSIER] : après une erreur, la ruse qui convient. Serveur intégré, trois écrans à la fois.
// On se trompe pour de vrai dans les potions et dans le cahier de l'école ; à la fin, le jeu propose une ruse pour CE calcul ; on la touche, elle s'explique sur ces nombres-là ; puis on revient au jeu.
// Sans erreur, rien n'est proposé dans les potions. Le lien des dragons est essayé par jeu-calcul/outils/jouer.js, qui y joue déjà toutes les missions.
'use strict';
const { chromium } = require('playwright'), http = require('http'), fs = require('fs'), path = require('path'), R = require('../ruses.js'), RAC = path.join(__dirname, '../..'), DOS = process.argv[2] || '';
let n = 0; const soucis = new Set(), il = (ok, t) => { n++; if (!ok) soucis.add(t); };
// lire un calcul dans une phrase : ni un morceau d'un calcul plus long, ni un nombre à virgule, ni un bout de grand nombre
for (const [t, attendu] of [['Combien font 9 × 8 ?', '9x8'], ['Calcule 53 − 28.', '53m28'], ['47\u00a0+\u00a029 = ?', '47p29'], ['2 + 3 + 4', ''], ['4,5 × 9', ''], ['12 × 3,5', ''], ['1 234 + 9', ''], ['9 × 1 000', ''], ['Le 9 et le 8', '']]) {
  const l = R.dansTexte(t, 'jeu-programme', 8); il((l ? l.href.match(/calcul=(\w+)/)[1] : '') === attendu, 'lu dans « ' + t + ' » : ' + (l && l.href));
}
il(R.lien(4.5, '×', 9, 'jeu-tables', 9) === null, 'un nombre à virgule n’a pas de ruse ici');
const T = { html: 'text/html', js: 'text/javascript', css: 'text/css', svg: 'image/svg+xml', woff2: 'font/woff2' };
const srv = http.createServer((q, r) => { let f = path.join(RAC, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, d) => { r.writeHead(e ? 404 : 200, { 'Content-Type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(d); }); });
async function ecran(nav, U, W, H) {
  const ou = W + 'x' + H + ' ', c = await nav.newContext({ viewport: { width: W, height: H }, hasTouch: true, reducedMotion: 'reduce' }), p = await c.newPage(); p.setDefaultTimeout(9000); p.on('pageerror', e => soucis.add(ou + 'erreur : ' + e.message));
  const photo = async t => { if (DOS) await p.screenshot({ path: DOS + '/retour-' + W + '-' + t + '.png' }); };
  const joueur = a => p.goto(U + 'joueurs/').then(() => p.evaluate(a => Joueurs.choisir(Joueurs.creer({ nom: 'Léo', perso: 'renard', couleur: Joueurs.COULEURS[0], age: a }).id), a));
  // le lien : bien visible, assez grand, entier dans l'écran ; il mène à la ruse, sur les mêmes nombres, puis ramène au jeu
  const suivre = async (nom, jeu, signes, id) => {
    const l = p.locator('#ruse'); il(await l.isVisible(), ou + nom + ' : pas de ruse proposée'); await l.scrollIntoViewIfNeeded(); await p.waitForTimeout(250); await photo(nom); const b = await l.boundingBox(), t = (await l.innerText()).trim();
    il(b.height >= 44 && b.x >= 0 && b.x + b.width <= W + 1 && b.y >= 0 && b.y + b.height <= H + 1, ou + nom + ' : le lien est mal posé ' + JSON.stringify(b)); if (signes) il(t.replace(/\u00a0/g, ' ').endsWith(signes), ou + nom + ' : « ' + t + ' » au lieu de ' + signes);
    const h = await l.getAttribute('href'); il(new RegExp('[?&]de=' + jeu + '(&|#)').test(h) && (!id || h.endsWith('#' + id)), ou + nom + ' : adresse ' + h); await l.click(); await p.waitForURL(/malin\.html/); await p.waitForSelector('#page button'); await p.waitForTimeout(300); await photo(nom + '-ruse');
    if (signes) { const tx = (await p.locator('body').first().evaluate(e => e.textContent)).replace(/\u00a0/g, ' '), vu = [0, 2].filter(i => new RegExp('(^|\\D)' + signes.split(' ')[i] + '(\\D|$)').test(tx)); il(vu.length > 0, ou + nom + ' : la ruse parle d’autres nombres que ' + signes); }; il(await p.isVisible('#maison'), ou + nom + ' : la ruse ne s’ouvre pas'); await p.click('#maison'); await p.waitForSelector('#retour:visible'); await p.click('#retour'); await p.waitForURL(new RegExp('/' + jeu + '/')); il(true, '');
  };
  const chiffres = async (v, s) => { for (const d of String(v)) await p.click(s(d)); await p.click(s('ok')); };
  try {
    /* les potions : le tableau magique ; une faute, puis tout juste */
    await joueur('9'); await p.goto(U + 'jeu-tables/');
    for (const faute of [false, true]) {
      await p.evaluate(() => { document.querySelector('#bravo').hidden = true; __tables.etat.age = '7'; __tables.rythme(0.1); __tables.tableau(); }); let rate = '';
      for (let i = 0; i < 16 && !await p.isVisible('#bravo'); i++) {
        await p.waitForFunction(() => !document.querySelector('#bravo').hidden || !__tables.etat.fini && !__tables.etat.bloque); if (await p.isVisible('#bravo')) break; const g = await p.evaluate(() => ({ a: __tables.etat.ex.a, b: __tables.etat.ex.b, rep: __tables.etat.ex.rep, t: __tables.etat.ex.t })), k = d => '.touche[data-k="' + d + '"]';
        if (faute && !rate && R.lien(g.a, '×', g.b, 'jeu-tables', 9) && g.t !== 'division') { await chiffres(g.rep + 1, k); rate = g.a + ' × ' + (g.t === 'trou' ? g.rep : g.b); await p.waitForFunction(() => !__tables.etat.bloque); }
        await chiffres(g.rep, k); await p.waitForFunction(() => __tables.etat.fini);
      }
      await p.waitForSelector('#bravo:visible'); if (faute && rate) await suivre('potions', 'jeu-tables', rate); else il(!await p.isVisible('#ruse'), ou + 'potions : une ruse est proposée sans aucune faute');
    }
    /* le cahier : une ligne reliée à une ruse, sans faute ; puis un calcul raté */
    for (const [cle, faux, id] of [['fr-cp-maths/doubles', 0, 'p-papillon'], ['fr-ce1-maths/plus9', 1, ''], ['fr-ce2-maths/tablesx', 1, ''], ['fr-cm2-maths/pourcent', 0, 'pourcent']]) {
      await joueur(/cp/.test(cle) ? '6' : /cm/.test(cle) ? '10' : '8'); await p.goto(U + 'jeu-programme/?classe=' + cle.split('/')[0] + '&ligne=' + cle.split('/')[1]); await p.waitForFunction(() => window.Cahier); const pr = await p.evaluate(() => Cahier.programme());
      if (pr !== cle.split('/')[0]) { il(0, ou + cle + ' : le cahier s’ouvre sur ' + pr); continue; }
      let signes = '';
      for (let essai = 0; essai < 30; essai++) {      // une question au clavier ou à cartes, avec un calcul lisible si l'on veut le rater
        await p.evaluate(() => Cahier.passer(4)); await p.waitForFunction(() => Cahier.etat().pret); const v = await p.evaluate(() => ({ type: Cahier.question().type, t: Cahier.question().dit + ' ; ' + document.querySelector('#scene .vue').textContent })), l = R.dansTexte(v.t, 'x', 8);
        if (/^(nombre|choix)$/.test(v.type) && (!faux || l)) { signes = l && l.texte.replace(/^.* pour /, '').replace(/\u00a0/g, ' '); break; }
      }
      const q = await p.evaluate(() => { const q = Cahier.question(); return { type: q.type, bon: q.bon, n: (q.options || []).length }; }), rep = async bon => { if (q.type === 'choix') await p.click('.reponse [data-k="' + (bon ? q.bon : (q.bon + 1) % q.n) + '"]'); else { for (const d of String(bon ? q.bon : q.bon + 1)) await p.click('.reponse [data-t="' + d + '"]'); await p.click('#ok'); } };
      if (await p.isVisible('.main .auclavier')) await p.click('.main .auclavier'); if (faux) await rep(false); await rep(true); await p.waitForSelector('#continuer'); await p.waitForTimeout(400); await p.click('#continuer'); await p.waitForSelector('.bilan'); await suivre(cle.replace(/\W/g, '-'), 'jeu-programme', faux ? signes : '', id);
    }
  } catch (e) { soucis.add(ou + 'PANNE ' + e.message.split('\n').slice(0, 2).join(' ')); await photo('panne'); }
  await c.close();
}
srv.listen(0, async () => {
  if (DOS) fs.mkdirSync(DOS, { recursive: true }); const nav = await chromium.launch(); await Promise.all([[390, 844], [844, 390], [768, 1024]].map(([w, h]) => ecran(nav, 'http://127.0.0.1:' + srv.address().port + '/', w, h)));
  await nav.close(); srv.close(); console.log(n + ' contrôles, ' + soucis.size + ' échec(s)' + (soucis.size ? '\n  ' + [...soucis].join('\n  ') : '')); process.exit(soucis.size ? 1 : 0);
});
