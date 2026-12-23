// Contrôle des missions de « La station météo » : node jeu-meteo/verifier.js   (code de sortie 0 si tout est bon)
// On vérifie que chaque manche est jouable (une seule bonne réponse, qui existe), que les dessins demandés existent,
// que les réponses chiffrées se retrouvent par le calcul (thermomètre, pluviomètre, graphiques, écarts),
// et que les textes sont propres (apostrophes, ponctuation, longueur).
'use strict';
var M = require('./donnees.js'), D = require('./dessins.js'), erreurs = 0, total = 0;
function dit(ok, quoi, detail) { total++; if (!ok) { erreurs++; console.log('  FAUX ' + quoi + (detail ? ' : ' + detail : '')); } }
var JOURS = ['lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi', 'dimanche'];
var moins = function (v) { return String(v).replace('-', '−'); };

function texte(t, ou, max) {
  dit(typeof t === 'string' && t.length > 0, ou, 'texte manquant'); if (typeof t !== 'string') return;
  dit(t.indexOf('\'') < 0, ou, 'apostrophe droite dans « ' + t + ' »');
  dit(!/ {2}|^ | $/.test(t), ou, 'espace en trop dans « ' + t + ' »');
  dit(!/\d-\d|[^a-zà-ÿ]-\d/i.test(t), ou, 'signe moins écrit avec un tiret dans « ' + t + ' »');
  dit(!/[a-zà-ÿ»][!?:;]/i.test(t), ou, 'il manque l’espace avant la ponctuation dans « ' + t + ' »');
  dit(!/\d(°C|mm|km)/.test(t), ou, 'il manque l’espace avant l’unité dans « ' + t + ' »');
  if (max) dit(t.length <= max, ou, 'texte trop long (' + t.length + ' > ' + max + ')');
}
function phrase(t, ou, max) { texte(t, ou, max); if (typeof t === 'string') dit(/[.!?…]$/.test(t), ou, 'pas de ponctuation finale dans « ' + t + ' »'); }
function scene(s, ou) {
  dit(s && typeof D.SCENES[s.t] === 'function', ou, 'scène inconnue ' + (s && s.t)); if (!s || !D.SCENES[s.t]) return;
  try { var svg = D.scene(s); dit(!/NaN|undefined|null/.test(svg), ou, 'le dessin « ' + s.t + ' » contient une valeur manquante'); } catch (e) { dit(false, ou, 'le dessin « ' + s.t + ' » plante : ' + e.message); }
}

// La réponse attendue d'une question sur un graphique, retrouvée par le calcul.
function calculer(m) {
  var v = m.scene.valeurs, c = m.calcul.split(':'), a, i, liste;
  var ext = function (f) { var b = f.apply(null, v); liste = v.map(function (x, k) { return x === b ? k : -1; }).filter(function (k) { return k >= 0; }); return liste.length === 1 ? JOURS[liste[0]] : 'ex æquo !'; };
  if (c[0] === 'max') return ext(Math.max);
  if (c[0] === 'min') return ext(Math.min);
  if (c[0] === 'val') return moins(v[+c[1]]) + ' ' + m.scene.unite;
  if (c[0] === 'zeros' || c[0] === 'negatifs') { liste = []; for (i = 0; i < 7; i++) if (c[0] === 'zeros' ? v[i] === 0 : v[i] < 0) liste.push(JOURS[i]); return liste.join(' et '); }
  if (c[0] === 'somme') { a = c[1].split('+'); return v[+a[0]] + v[+a[1]] + ' ' + m.scene.unite; }
  if (c[0] === 'total') return v.reduce(function (x, y) { return x + y; }, 0) + ' ' + m.scene.unite;
  if (c[0] === 'ecart') { a = c[1].split('-'); i = v[+a[1]] - v[+a[0]]; return (i > 0 ? 'est montée de ' : 'a baissé de ') + Math.abs(i) + ' degrés'; }
  return '?';
}

var CONTROLES = {
  qcm: function (m, ou) {
    var ids = m.choix.map(function (c) { return typeof c === 'string' ? c : c.id; });
    dit(ids.length >= 2 && ids.length <= 4, ou, 'il faut 2 à 4 choix');
    dit(new Set(ids).size === ids.length, ou, 'choix en double');
    dit(ids.filter(function (i) { return i === m.bon; }).length === 1, ou, 'la bonne réponse « ' + m.bon + ' » doit être une fois dans les choix');
    if (m.mode === 'picto') m.choix.forEach(function (c) { dit(!!D.PICTOS[c] && !!M.NOMS[c], ou, 'pictogramme ou nom manquant : ' + c); });
    else if (m.mode === 'scene') { dit(!m.scene, ou, 'pas de grande scène quand les choix sont des fenêtres'); m.choix.forEach(function (c) { scene(c.scene, ou); texte(c.nom, ou + ' (nom)'); }); }
    else { dit(!m.mode, ou, 'mode inconnu'); m.choix.forEach(function (c) { texte(c, ou + ' (choix)', 52); }); }
    if (m.mode !== 'scene') { dit(!!m.scene, ou, 'il faut une scène'); if (m.scene) scene(m.scene, ou); }
    if (m.scene && m.scene.t === 'lecture') { dit(m.bon === moins(m.scene.val) + ' °C', ou, 'le thermomètre montre ' + m.scene.val); dit(m.scene.val >= m.scene.min && m.scene.val <= m.scene.max, ou, 'valeur hors du thermomètre'); }
    if (m.scene && m.scene.t === 'pluvio') dit(m.bon === m.scene.mm + ' mm' && m.scene.mm <= 30, ou, 'le pluviomètre contient ' + m.scene.mm + ' mm');
    if (m.calcul) dit(calculer(m) === m.bon, ou, 'le calcul « ' + m.calcul + ' » donne « ' + calculer(m) + ' », pas « ' + m.bon + ' »');
    if (m.scene && (m.scene.t === 'barres' || m.scene.t === 'courbe')) {
      dit(!!m.calcul, ou, 'question de graphique sans calcul de contrôle');
      m.scene.valeurs.forEach(function (v) { dit(v >= (m.scene.min || 0) && v <= m.scene.max && v % m.scene.pas === 0, ou, 'valeur ' + v + ' illisible sur le graphique'); });
      dit(m.scene.valeurs.length === 7, ou, 'il faut sept jours');
    }
    if (m.scene && m.scene.t === 'thermos') m.scene.liste.forEach(function (e) { dit(e.val >= m.scene.min && e.val <= m.scene.max, ou, 'valeur hors du thermomètre'); });
  },
  habille: function (m, ou) {
    dit(!!M.REFUS[m.temps], ou, 'temps inconnu');
    m.bons.forEach(function (h) { dit(!!M.HABITS[h] && !!D.HABITS[h] && M.HABITS[h].pour.indexOf(m.temps) >= 0, ou, h + ' ne va pas pour ' + m.temps); });
    m.autres.forEach(function (h) { dit(!!M.HABITS[h] && !!D.HABITS[h] && M.HABITS[h].pour.indexOf(m.temps) < 0, ou, h + ' irait aussi pour ' + m.temps); if (M.HABITS[h]) phrase(M.REFUS[m.temps][M.HABITS[h].pour[0]], ou + ' (refus)'); });
    dit(m.bons.length + m.autres.length <= 7, ou, 'trop d’habits à l’écran');
    scene({ t: 'paysage', temps: m.temps, lou: m.bons }, ou);
  },
  regle: function (m, ou) {
    var bon = function (v) { return m.exact != null ? v === m.exact : (m.maxi == null || v <= m.maxi) && (m.mini == null || v >= m.mini); }, n = 0, v;
    for (v = m.min; v <= m.max; v += m.pas) if (bon(v)) n++;
    dit(n > 0, ou, 'aucun réglage ne réussit');
    dit(!bon(m.val), ou, 'c’est déjà réussi au départ');
    dit((m.val - m.min) % m.pas === 0 && m.val >= m.min && m.val <= m.max, ou, 'départ hors des crans');
    dit(m.vue === 'mare' || m.vue === 'bocal', ou, 'vue inconnue');
    if (m.vue === 'bocal') { var e0 = D.etatEau(m.val), ok = false; for (v = m.min; v <= m.max; v += m.pas) if (bon(v) && D.etatEau(v) !== e0) ok = true; dit(ok, ou, 'l’eau doit changer d’état'); for (v = m.min; v <= m.max; v += m.pas) if (bon(v)) dit(D.etatEau(v) === D.etatEau(m.mini != null ? m.mini : m.maxi), ou, 'tous les réglages réussis doivent donner le même état'); }
    scene({ t: 'regle', vue: m.vue, val: m.val, cfg: { x: 110, haut: 70, bas: 400, min: m.min, max: m.max, trait: 1, chiffre: 5 } }, ou);
  },
  pose: function (m, ou) {
    scene(m.scene, ou);
    var ids = m.cases.map(function (c) { return c.id; });
    dit(new Set(ids).size === ids.length, ou, 'cases en double');
    dit(new Set(m.jetons.map(function (j) { return j.id; })).size === m.jetons.length, ou, 'jetons en double');
    m.jetons.forEach(function (j) {
      dit(j.va == null || ids.indexOf(j.va) >= 0, ou, 'le jeton ' + j.id + ' va vers une case inconnue');
      dit(!!(j.txt || (j.p && D.PICTOS[j.p]) || (j.h && D.HABITS[j.h])), ou, 'le jeton ' + j.id + ' n’a pas de dessin');
      texte(j.nom || j.txt, ou + ' (jeton)');
    });
    m.cases.forEach(function (c) {
      var n = m.jetons.filter(function (j) { return j.va === c.id; }).length;
      if (!m.libre) dit(m.bacs ? n >= 2 : n === 1, ou, 'la case ' + c.id + ' reçoit ' + n + ' jeton(s)');
      dit(c.x - c.l / 2 >= 0 && c.x + c.l / 2 <= 800 && c.y - c.h / 2 >= 0 && c.y + c.h / 2 <= 500, ou, 'la case ' + c.id + ' sort de la scène');
      texte(c.nom, ou + ' (case)');
    });
    if (m.bulletin) {
      m.cases.forEach(function (c) { var z = D.ZONES[c.id]; dit(!!z && !!M.REGIONS[c.id] && Math.abs(z.x - c.x) < 12 && Math.abs(z.y - c.y) < 12, ou, 'la case ' + c.id + ' n’est pas sur sa région'); });
      m.jetons.forEach(function (j) { dit(!!M.BULLETIN[j.id], ou, 'pas de phrase de bulletin pour ' + j.id); });
      // la consigne doit annoncer chaque temps au bon endroit, et rien d'autre
      if (!m.libre) m.jetons.forEach(function (j) {
        var mot = M.BULLETIN[j.id].replace(/^(un beau|beaucoup de|de la|de l’|des|du|de) ?/, ''), dans = m.dis.toLowerCase().indexOf(mot) >= 0;
        dit(dans === !!j.va, ou, '« ' + mot + ' » ' + (j.va ? 'manque dans la consigne' : 'est dans la consigne mais ne se pose nulle part'));
        if (j.va && dans) { var lieu = { N: 'au nord', S: 'au sud', E: 'à l’est', O: 'à l’ouest' }[j.va], bout = m.dis.toLowerCase().split(mot)[1] || ''; dit(bout.replace(/^[ ,]*/, '').indexOf(lieu) === 0, ou, '« ' + mot + ' » devrait être suivi de « ' + lieu + ' »'); }
      });
    } else phrase(m.bravo, ou + ' (bravo)', 200);
    for (var i = 0; i < m.cases.length; i++) for (var k = i + 1; k < m.cases.length; k++) { var a = m.cases[i], b = m.cases[k]; dit(Math.abs(a.x - b.x) >= (a.l + b.l) / 2 || Math.abs(a.y - b.y) >= (a.h + b.h) / 2, ou, 'les cases ' + a.id + ' et ' + b.id + ' se chevauchent'); }
  },
  sim: function (m, ou) { dit(m.etapes.length === 3, ou, 'il faut trois étapes'); m.etapes.forEach(function (e) { phrase(e, ou + ' (étape)', 190); }); scene({ t: 'cycle', sim: true, mots: m.mots }, ou); },
  arc: function (m, ou) { phrase(m.dis2, ou + ' (dis2)', 170); scene({ t: 'arc' }, ou); dit(M.COULEURS.length === 6, ou, 'six couleurs'); M.COULEURS.forEach(function (c) { dit(m.bravo.toLowerCase().indexOf(c.id) >= 0, ou, 'la couleur ' + c.id + ' manque dans le bravo'); }); },
  orage: function (m, ou) {
    dit(m.bon === String(m.n) && m.choix.indexOf(m.bon) >= 0 && new Set(m.choix).size === m.choix.length, ou, 'la bonne réponse doit être le nombre de secondes');
    dit(m.n % 3 === 0 && m.n <= 9, ou, 'un nombre de secondes multiple de 3, pas trop long'); phrase(m.dis2, ou + ' (dis2)', 170); scene({ t: 'orage' }, ou);
  }
};

['4', '7'].forEach(function (age) {
  var liste = M.MISSIONS[age], chaps = M.CHAPITRES[age].map(function (c) { return c.id; }), manches = 0;
  dit(new Set(liste.map(function (q) { return q.id; })).size === liste.length, age + ' ans', 'missions en double');
  M.CHAPITRES[age].forEach(function (c) { dit(!!D.PICTOS[c.picto], 'chapitre ' + c.id, 'pictogramme inconnu'); texte(c.nom, 'chapitre ' + c.id, 26); dit(liste.some(function (q) { return q.chap === c.id; }), 'chapitre ' + c.id, 'chapitre vide'); });
  liste.forEach(function (q) {
    var ou = age + ' ans / ' + q.id;
    dit(chaps.indexOf(q.chap) >= 0, ou, 'chapitre inconnu'); dit(!!D.PICTOS[q.picto], ou, 'pictogramme inconnu : ' + q.picto);
    texte(q.titre, ou + ' (titre)', 26); phrase(q.savoir, ou + ' (savoir)', 190);
    dit(q.manches.length >= 2 && q.manches.length <= 8, ou, 'entre 2 et 8 manches');
    q.manches.forEach(function (m, i) {
      var o = ou + ' / manche ' + (i + 1) + ' (' + m.type + ')'; manches++;
      dit(!!CONTROLES[m.type], o, 'type inconnu'); if (!CONTROLES[m.type]) return;
      if (m.type !== 'sim') phrase(m.dis, o + ' (consigne)', 170);
      if (!(m.type === 'pose' && m.bulletin)) phrase(m.bravo, o + ' (bravo)', 200);
      CONTROLES[m.type](m, o);
    });
    // à 4 ans, on ne lit pas : jamais de réponse écrite
    if (age === '4') q.manches.forEach(function (m, i) { dit(!(m.type === 'qcm' && !m.mode) && !(m.type === 'pose' && m.jetons.some(function (j) { return j.txt; })), ou + ' / manche ' + (i + 1), 'réponse écrite à 4 ans'); });
  });
  console.log(age + ' ans : ' + liste.length + ' missions, ' + manches + ' manches');
});
Object.keys(M.NOMS).forEach(function (k) { dit(!!D.PICTOS[k], 'noms', 'pas de dessin pour ' + k); texte(M.NOMS[k], 'nom ' + k); });
Object.keys(D.PICTOS).forEach(function (k) { dit(!/NaN|undefined/.test(D.picto(k)), 'pictogramme ' + k, 'valeur manquante'); });
Object.keys(D.HABITS).forEach(function (k) { dit(!!M.HABITS[k], 'habit ' + k, 'pas de nom'); });
['soleil', 'eclaircies', 'nuages', 'pluie', 'neige', 'vent', 'orage', 'arcenciel', 'brouillard'].forEach(function (t) { scene({ t: 'paysage', temps: t, manche: true, bonhomme: true, lou: Object.keys(D.HABITS) }, 'paysage ' + t); });

console.log(erreurs ? erreurs + ' erreur(s) sur ' + total + ' contrôles' : 'Tout est bon : ' + total + ' contrôles.');
process.exit(erreurs ? 1 : 0);
