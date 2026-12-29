// Les cinq âges d'essai pour outils-jeux/ages.js : le marché d'Echternach. Rien n'est fermé à personne : les petits font la première étape de deux boutiques, les grands les deux étapes ; puis chacun regarde sa liste.
'use strict';
const B = require('../boutiques-echternach.js');
module.exports = {
  requete: 'essai&presse&lieu=echternach', tolere: null,
  pret: () => !!document.getElementById('entrer'),
  partie: async (J, age) => {
    // le dessin est très lent sans carte graphique : on ne dessine que pour regarder
    await J.eval(() => { const P = WebGL2RenderingContext.prototype; ['drawElements', 'drawArrays', 'drawElementsInstanced', 'drawArraysInstanced'].forEach(f => { const v = P[f]; P[f] = function () { if (window.__dessine) return v.apply(this, arguments); }; }); });
    const act = async a => { await J.attendre(a => { const b = document.querySelector(`#bGeste [data-a="${a}"]`); return b && !b.disabled; }, a, 'le bouton ' + a, 60000); await J.clic(`#bGeste [data-a="${a}"]`); };
    await J.attendre(() => window.__marche && !document.getElementById('entrer').disabled, null, 'la place', 60000); await J.controle('accueil'); await J.clic('#entrer'); await J.attendre(() => !document.getElementById('courses').hidden, null, 'la liste'); const fin = age <= 7 ? 1 : 2; let etapes = 0;
    for (const id of ['fruits', 'livres']) {
      const b = B.par(id); await J.clic('#courses'); await J.attendre(() => document.querySelector('#page .etals'), null, 'les courses'); if (id === 'fruits') await J.controle('liste');
      await J.clic(`#page [data-boutique="${id}"]`); await J.attendre(() => document.getElementById('motBouton').textContent === 'Entrer' && !document.getElementById('mot').hidden, null, 'la porte ' + id, 60000); await J.clic('#motBouton'); await J.attendre(() => !document.getElementById('boutique').hidden, null, 'la salle ' + id, 60000); J.verifie((await J.dit()).some(t => t.includes(b.salut.slice(0, 12))), 'le marchand parle : ' + id);
      await J.clic('#bNiveaux [data-n="0"]');      // un grand arrive à la deuxième étape
      for (let k = 0; k < fin; k++) {
        const N = b.niveaux[k]; await act(String(N.sur)); await J.controle(id + (k + 1)); await jouer(id, k);
        await J.attendre(() => document.getElementById('page').classList.contains('trouve') && !document.getElementById('feuille').hidden, null, 'réussi ' + id + (k + 1), 60000); etapes++; await J.controle('réussi ' + id + (k + 1)); if (k + 1 < fin) await J.clic('#page [data-niveau="1"]');
      }
      await J.clic('#page [data-sortir]'); await J.attendre(() => document.getElementById('boutique').hidden, null, 'dehors');
    }
    J.verifie(await J.eval(() => document.getElementById('nCourses').textContent) === '2/9', 'deux courses faites'); J.note(etapes + ' étapes');
    async function jouer(id, k) {
      const N = B.par(id).niveaux[k];
      if (N.objets) { for (const x of N.objets) { await J.attendre(nom => __marche.etat().agir && !document.getElementById('etiq').hidden && document.getElementById('etiq').textContent === nom, x[0], 'la chose à ranger : ' + x[0], 60000); await act('c' + x[1]); } return; }
      const l = N.rang.slice(); for (const m of N.placer) { await J.attendre(m => document.getElementById('bDit').textContent.endsWith(m), m, 'le livre ' + m, 60000); const bon = l.filter(x => x < m).length; await act('p' + bon); l.splice(bon, 0, m); }
    }
  }
};
