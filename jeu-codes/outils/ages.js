// Les cinq âges d'essai pour outils-jeux/ages.js : la fiche proposée, puis des enquêtes résolues en entier (avec deux erreurs voulues dès 9 ans).
'use strict';
var Z = '#feuille ';
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(50); }
function etat(J) { return J.eval(function () { return window.__codes.etat(); }); }
function nom(J, g) { return J.eval(function (g) { return CODES_DONNEES.glyphes[g].n; }, g); }
async function touche(J, boite, s) { await tape(J, Z + boite + (/^\d$/.test(s) ? ' button:text-is("' + s + '")' : ' button[aria-label="' + await nom(J, s) + '"]')); }
async function essayer(J, code) { for (var s of code) if (await J.page.locator(Z + '.touchesM button' + (/^\d$/.test(s) ? ':text-is("' + s + '")' : '[aria-label="' + await nom(J, s) + '"]')).isEnabled()) await touche(J, '.touchesM', s); await tape(J, Z + '.essayer'); }
async function faute(J, d, n) {
  if (d.type === 'nombres') { await tape(J, Z + '.pave button:text-is("' + (d.reponse === 1 ? 2 : 1) + '")'); await tape(J, Z + '.pave .vert'); await J.pause(200); for (var k = 0; k < 3; k++) await tape(J, Z + '.pave .gris'); }
  else if (d.type === 'deduction') await essayer(J, d.indices[n].essai);
  else if (d.clair) await tape(J, Z + '.clavier button:text-is("' + (d.clair[0] === 'Q' ? 'K' : 'Q') + '")');
}
async function juste(J, d) {
  var x;
  if (d.type === 'suite') await touche(J, '.plateau', d.reponse);
  if (d.type === 'intrus') await tape(J, Z + '.carteI >> nth=' + d.reponse);
  if (d.type === 'coffre') for (x of d.code) { await touche(J, '.touches', x); await J.pause(100); }
  if (d.clair) for (x of d.clair.replace(/ /g, '')) await tape(J, Z + '.clavier button:text-is("' + x + '")');
  if (d.type === 'nombres') { for (x of String(d.reponse)) await tape(J, Z + '.pave button:text-is("' + x + '")'); await tape(J, Z + '.pave .vert'); }
  if (d.type === 'deduction') await essayer(J, d.code);
}
async function enquete(J, i, dur) {
  for (var tour = 0; tour < 9; tour++) {
    await J.pause(700); var s = await etat(J), d = s.def, n = 'e' + (s.livre) + '_' + (i + 1) + '.' + (s.e + 1) + '_' + d.type;
    J.verifie(s.i === i, 'on est à l’enquête ' + (s.i + 1) + ', attendu ' + (i + 1)); await J.pause(500); await J.controle(n);
    if (dur) for (var k = 0; k < 2; k++) { await faute(J, d, k); await J.pause(900); if (k || d.type === 'cesar') await J.controle(n + ' aide' + (k + 1)); }
    if (dur && /cesar|vigenere/.test(d.type)) await J.pause(1800);
    await juste(J, d);
    await J.attendre(function (t) { var e = window.__codes.etat(); return e.resolu || e.tour !== t; }, s.tour, 'bonne réponse acceptée (' + n + ')', 9000);
    if ((await etat(J)).resolu) { await J.pause(1400); if (dur) await J.controle(n + ' resolu'); return; }
  }
  throw new Error('enquête sans fin');
}
module.exports = {
  // sur la feuille d'un téléphone, claviers et cases ne peuvent pas tous faire 44 px : même seuil que le robot du jeu (29 px). Les boutons des autres écrans (#…) restent exigés à 44
  tolere: /^cible de (29|[3-9]\d|\d{3})×(29|[3-9]\d|\d{3}) : (button «|\.(gris|vert|sym|essayer|img)\b)/,
  pret: function () { return !!window.__codes && !!document.querySelector('.badge .photo svg'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic('.badge[data-age="' + (age <= 5 ? 4 : 7) + '"]'); await J.pause(900); await J.controle('tableau');
    var c = await J.eval(function () { return { p: [].findIndex.call(document.querySelectorAll('.fiche'), function (f) { return f.classList.contains('prochaine'); }), livre: window.__codes.etat().livre, autre: !document.querySelector('#autrePage').hidden }; }), i, d;
    J.note('tableau ' + c.livre + ', fiche ' + (c.p + 1));
    J.verifie(c.p === { 3: 0, 5: 4, 7: 0, 9: 0, 12: 8 }[age] && c.livre === (age <= 5 ? '4' : age < 9 ? '7' : '9') && c.autre === age >= 9, age + ' ans : ' + JSON.stringify(c));
    if (c.autre) { await J.clic('#autrePage'); await J.pause(700); await J.controle('autre page'); J.verifie((await etat(J)).livre === '7', 'les premières enquêtes restent là'); await J.clic('#autrePage'); await J.pause(700); }
    for (i of { 3: [0, 1, 2], 5: [4, 5], 7: [0, 1], 9: [0, 1, 2, 3, 4], 12: [8, 9, 5, 6, 7] }[age]) {
      await tape(J, '.fiche >> nth=' + i); await enquete(J, i, age >= 9); 
      if (i === 8) { await tape(J, '#suite'); await J.pause(700); J.verifie((await etat(J)).i === 9, 'après la fiche 9, la fiche 10'); }
      await J.clic('#maison'); await J.pause(600);
    }
    d = await J.eval(function () { return JSON.parse(localStorage.getItem('jeu-codes')); }); J.verifie(d.fait[c.livre].filter(Boolean).length === { 3: 3, 5: 2, 7: 2, 9: 5, 12: 5 }[age], 'réussites gardées : ' + JSON.stringify(d.fait));
    if (age === 12) {          // la fin du second tableau : la carte de maître espion
      await J.eval(function () { var m = JSON.parse(localStorage.getItem('jeu-codes')); m.fait['9'] = [1, 1, 1, 1, 1, 1, 1, 0, 1, 1]; localStorage.setItem('jeu-codes', JSON.stringify(m)); });
      await J.page.reload(); await J.page.waitForSelector('.badge[data-age="7"]'); await J.pause(600); await J.clic('.badge[data-age="7"]'); await J.pause(700);
      await tape(J, '.fiche.prochaine'); await enquete(J, 7, false); await tape(J, '#suite'); await J.pause(6000); await J.controle('fin');
      J.verifie(await J.eval(function () { return document.querySelector('#grade').textContent === 'Maître espion'; }), 'la carte dit « Maître espion »');
    }
    J.verifie(await J.eval(function () { return !!JSON.parse(localStorage.getItem('joueurs-crans-essai1')); }), 'les réussites sont notées');
  }
};
