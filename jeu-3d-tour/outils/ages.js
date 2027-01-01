// Les cinq âges d'essai pour outils-jeux/ages.js. Rien n'est fermé à personne : le même chemin pour tous ; les petits s'arrêtent à la première étape de deux secrets, les grands vont jusqu'à la troisième.
'use strict';
const S = require('../secrets.js');
module.exports = {
  requete: 'essai&presse', tolere: null,
  pret: () => !!document.getElementById('entrer'),
  partie: async (J, age) => {
    // le dessin est très lent sans carte graphique : on ne dessine que pour regarder
    await J.eval(() => { const P = WebGL2RenderingContext.prototype; ['drawElements', 'drawArrays', 'drawElementsInstanced', 'drawArraysInstanced'].forEach(f => { const v = P[f]; P[f] = function () { if (window.__dessine) return v.apply(this, arguments); }; }); });
    await J.attendre(() => window.__tour && !document.getElementById('entrer').disabled, null, 'la tour', 60000); await J.controle('accueil'); await J.clic('#entrer'); await J.attendre(() => !document.getElementById('carte').hidden, null, 'la promenade'); await J.controle('promenade'); let etapes = 0;
    for (const id of ['toits', 'regle']) {
      const s = S.LISTE.find(x => x.id === id); await J.clic('#carte'); await J.clic(`[data-lieu="${id}"]`); await J.attendre(b => document.getElementById('motBouton').textContent === b, s.bouton, 'le signe ' + id); J.verifie((await J.dit()).some(t => t.includes(s.signe.slice(0, 20))), 'le signe est dit : ' + id); await J.clic('#motBouton');
      for (let k = 1; k <= (age <= 7 ? 1 : 3); k++) {
        await J.attendre(() => !document.getElementById('secret').hidden, null, 'le secret ' + id); await J.clic(`#sNiveaux [data-n="${k - 1}"]`);      // l’étape du robot : entre elles, il y en a de plus douces
        await J.attendre(k => document.querySelector(`#sNiveaux [data-n="${k - 1}"]`).hasAttribute('aria-current'), k, id + k); await J.controle(id + k); const N = s.niveaux[k - 1];
        if (id === 'toits' && k === 1) { for (let i = 0; i < S.NIVEAUX - 1; i++) await J.clic('#geste [data-a="p"]'); await J.clic('#geste [data-a="f"]'); }
        if (id === 'regle' && k === 1) { await J.eval(() => { const e = document.getElementById('bras'); e.value = 60; e.dispatchEvent(new Event('input')); e.dispatchEvent(new Event('change')); }); await J.attendre(() => !document.getElementById('choix').hidden, null, 'la règle juste'); }
        if (N.choix) await J.clic(`#choix [data-v="${N.bon}"]`); else if (N.bon !== undefined) { for (const c of String(N.bon)) await J.clic(`#clavier [data-c="${c}"]`); await J.clic('#clavier [data-c="OK"]'); }
        await J.attendre(() => document.getElementById('page').classList.contains('trouve') && !document.getElementById('feuille').hidden, null, 'trouvé ' + id + k); etapes++; await J.controle('trouvé ' + id + k); if (k < (age <= 7 ? 1 : 3)) await J.clic('[data-suite]'); else await J.clic('[data-promenade]');
      }
    }
    J.note(etapes + ' étapes');
  }
};
