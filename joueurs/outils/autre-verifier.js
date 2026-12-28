/* Vérifie un moment « comprendre l'autre » sans navigateur. Appelé par le verifier.js de chaque jeu : require('../joueurs/outils/autre-verifier.js')(__dirname) rend la liste des soucis.
 * Tous les moments d'un coup : node joueurs/outils/autre-verifier.js, avec des histoires abîmées exprès, qui doivent être refusées. */
'use strict';
const fs = require('fs'), path = require('path'), A = require('../autre.js');
const MORALE = /bon enfant|sois gentil|il faut être gentil|c’est mal|tu as perdu|perdu !|vilain|méchant enfant|honte/i, TROP = 235;
function controler(H, dossier) {
  const S = [], dis = (ok, t) => { if (!ok) S.push(t); }, T = [], texte = (t, ou, max) => { dis(typeof t === 'string' && t.length > 1, 'texte vide : ' + ou); T.push([t, ou, max || TROP]); };
  const etats = new Set(), etat = (s, ou) => { let d = ''; try { d = H.scene(s); } catch (e) { dis(0, 'dessin en panne : ' + s + ', ' + e.message); return; } dis(d.length > 200, 'dessin vide : ' + ou); dis(!/undefined|NaN|\[object/.test(d), 'dessin abîmé : ' + s); etats.add(d); };
  dis(A.CLES.indexOf(H.cle) >= 0, 'clé absente de Autre.CLES : ' + H.cle); dis(/^[a-z]+$/.test(H.id || ''), 'identifiant'); ['titre', 'de', 'retour'].forEach(k => texte(H[k], k, 40));
  texte(H.etonne.t, 'étonne'); etat(H.etonne.s, 'étonne');
  dis(H.pari.choix.length === 3, 'trois paris'); texte(H.pari.q, 'pari', 80); H.pari.choix.forEach((c, i) => { texte(c[0], 'pari ' + i, 60); texte(c[1], 'après le pari ' + i, 130); });
  texte(H.regarde.t, 'regarde', 90); etat(H.regarde.s, 'regarde'); dis(H.regarde.points.length >= 2, 'deux choses à regarder au moins');
  H.regarde.points.forEach((p, i, l) => { dis(p[0] > 34 && p[0] < 366 && p[1] > 26 && p[1] < 274, 'loupe hors du dessin : ' + p[3]); texte(p[2], 'loupe ' + i, 130); texte(p[3], 'nom de la loupe ' + i, 40); l.slice(i + 1).forEach(q => dis(Math.hypot(p[0] - q[0], p[1] - q[1]) > 74, 'deux loupes l’une sur l’autre')); });
  const ouvre = (l, ou) => { dis(l.some(c => c[2]), ou + ' : rien n’ouvre un chemin'); dis(l.some(c => !c[2]), ou + ' : aucun choix ne montre autre chose'); };
  dis(H.demande.choix.length === 2, 'deux questions'); ouvre(H.demande.choix, 'demande'); texte(H.demande.q, 'demande', 130); etat(H.demande.s, 'demande'); H.demande.choix.forEach((c, i) => { texte(c[0], 'question ' + i, 70); texte(c[1], 'réponse ' + i, 160); etat(c[3], 'réponse ' + i); });
  texte(H.place.t, 'à sa place', 170); texte(H.place.bouton, 'bouton de la place', 40); etat(H.place.s, 'à sa place'); if (H.place.puis) { texte(H.place.puis.t, 'l’autre place', 170); etat(H.place.puis.s, 'l’autre place'); texte(H.place.puis.bouton, 'l’autre place', 40); }
  if (H.place.essai) { dis(H.place.essai.choix.filter(c => c[2]).length === 1, 'un seul essai juste'); H.place.essai.choix.forEach((c, i) => { texte(c[0], 'essai ' + i, 20); texte(c[1], 'essai ' + i, 130); }); etat(H.place.essai.s, 'essai'); }
  dis(H.decide.choix.length === 3, 'trois décisions'); ouvre(H.decide.choix, 'décide'); texte(H.decide.q, 'décide', 80); const effets = H.decide.choix.map((c, i) => { texte(c[0], 'décision ' + i, 60); texte(c[1], 'effet ' + i); etat(c[3], 'effet ' + i); return H.scene(c[3]); });
  dis(new Set(effets).size === 3, 'deux décisions montrent le même dessin'); dis(effets.every(d => d !== H.scene(H.demande.s)), 'une décision ne change rien au dessin');
  dis(H.vrai.choix.length === 3 && H.vrai.bon >= 0 && H.vrai.bon < 3, 'histoire vraie'); texte(H.vrai.q, 'histoire vraie'); texte(H.vrai.t, 'histoire vraie, la réponse', 250); H.vrai.choix.forEach((c, i) => texte(c, 'histoire vraie ' + i, 60)); etat(H.vrai.s, 'vrai'); etat(H.vrai.apres || H.vrai.s, 'après'); if (H.vrai.doute) texte(H.vrai.doute, 'doute', 150);
  texte(H.relie, 'relie', 130); etat(H.fin, 'fin');
  T.forEach(([t, ou, max]) => { if (typeof t !== 'string') return; dis(t.length <= max, ou + ' trop long (' + t.length + ' > ' + max + ')'); dis(!/'/.test(t), ou + ' : apostrophe droite'); dis(!/undefined|NaN|<|\p{Extended_Pictographic}/u.test(t), ou + ' : texte abîmé'); dis(!MORALE.test(t), ou + ' : une morale récitée « ' + t + ' »'); dis(!/\b(chez toi|ta famille|tes parents|raconte)\b/i.test(t) || /Rentre chez toi/.test(t), ou + ' : demande à l’enfant de parler de lui'); });
  if (dossier) {
    const p = fs.readFileSync(path.join(dossier, 'autre.html'), 'utf8'), i = fs.readFileSync(path.join(dossier, 'index.html'), 'utf8');
    dis(p.includes('<title>' + H.titre + '</title>'), 'le titre de la page n’est pas celui de l’histoire'); [...p.matchAll(/(?:src|href)="([^":]+)"/g)].forEach(m => dis(fs.existsSync(path.join(dossier, m[1].split('?')[0])), 'fichier absent : ' + m[1])); dis(/class="versAutre[^"]*" href="autre\.html"/.test(i), 'le jeu ne mène pas à son moment');
    dis(fs.readFileSync(path.join(__dirname, '../../outils-jeux/sources.md'), 'utf8').includes('`' + path.basename(dossier) + '/autre.js`'), 'histoire vraie sans source dans outils-jeux/sources.md');
  }
  return S;
}
module.exports = dossier => { globalThis.Autre = A; A.HISTOIRE = null; delete require.cache[path.join(dossier, 'autre.js')]; require(path.join(dossier, 'autre.js')); return controler(A.HISTOIRE, dossier); };
module.exports.controler = controler;
if (require.main === module) {
  const R = path.join(__dirname, '../..'), jeux = fs.readdirSync(R).filter(d => fs.existsSync(path.join(R, d, 'autre.js')) && d !== 'joueurs'); let ko = 0;
  jeux.forEach(j => { const l = module.exports(path.join(R, j)); ko += l.length; console.log((l.length ? '✗ ' : '✓ ') + j + (l.length ? '\n    ' + l.join('\n    ') : ' : « ' + A.HISTOIRE.titre + ' »')); });
  if (jeux.length !== A.CLES.length) { ko++; console.log('✗ ' + jeux.length + ' histoires pour ' + A.CLES.length + ' clés'); }
  // des histoires abîmées exprès : chacune doit être refusée
  const H = A.HISTOIRE, casse = f => { const h = Object.assign({}, H); ['etonne', 'pari', 'regarde', 'demande', 'place', 'decide', 'vrai'].forEach(k => { h[k] = JSON.parse(JSON.stringify(H[k])); }); f(h); return controler(h); };
  [['une clé inconnue', h => { h.cle = 'zut'; }], ['aucune bonne décision', h => h.decide.choix.forEach(c => { c[2] = 0; })], ['un état sans dessin propre', h => { h.decide.choix[0][3] = h.decide.choix[1][3]; }], ['une morale', h => { h.decide.choix[0][1] = 'Un bon enfant aide toujours.'; }], ['une loupe hors du dessin', h => { h.regarde.points[0][0] = 395; }], ['un texte trop long', h => { h.etonne.t += h.etonne.t + h.etonne.t; }], ['un texte vide', h => { h.vrai.t = ''; }], ['la vie de l’enfant', h => { h.pari.q = 'Raconte ce qui t’est arrivé.'; }]]
    .forEach(([n, f]) => { const l = casse(f); if (!l.length) ko++; console.log((l.length ? '✓ refusé : ' : '✗ accepté : ') + n); });
  console.log(ko ? ko + ' souci(s)' : 'Tout va bien.'); process.exit(ko ? 1 : 0);
}
