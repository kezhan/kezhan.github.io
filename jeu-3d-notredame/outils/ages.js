// The five test ages for outils-jeux/ages.js. Nothing is closed to anybody: the same way for all; the small ones stop at the first step of two secrets, the older ones go to the third.
'use strict';
const S = require('../secrets.js');
module.exports = {
  requete: 'essai&presse', tolere: null,
  pret: () => !!document.getElementById('entrer'),
  partie: async (J, age) => {
    await J.attendre(() => window.__lieu && !document.getElementById('entrer').disabled, null, 'l’église', 60000);
    // drawing is very slow without a graphics card: draw only to look
    await J.eval(() => { const P = WebGL2RenderingContext.prototype; ['drawElements', 'drawArrays', 'drawElementsInstanced', 'drawArraysInstanced'].forEach(f => { const v = P[f]; P[f] = function () { if (window.__dessine) return v.apply(this, arguments); }; }); });
    await J.controle('accueil'); await J.clic('#entrer'); await J.attendre(() => !document.getElementById('carte').hidden, null, 'la promenade'); await J.controle('promenade'); const fin = age <= 7 ? 1 : 3; let etapes = 0;
    for (const id of ['foret', 'cloches']) {
      const s = S.LISTE.find(x => x.id === id); await J.clic('#carte'); await J.clic(`[data-lieu="${id}"]`); await J.attendre(b => document.getElementById('motBouton').textContent === b, s.bouton, 'le signe ' + id); J.verifie((await J.dit()).some(t => t.includes(s.signe.slice(0, 20))), 'le signe est dit : ' + id); await J.clic('#motBouton');
      for (let k = 1; k <= fin; k++) {
        await J.attendre(() => !document.getElementById('secret').hidden, null, 'le secret ' + id); if (k === 1) await J.clic('#sNiveaux [data-n="0"]');      // an older child arrives further than the first step
        await J.attendre(k => document.querySelector(`#sNiveaux [data-n="${k - 1}"]`).hasAttribute('aria-current'), k, id + k); await J.controle(id + k); const N = s.niveaux[k - 1], act = async a => { await J.attendre(q => { const b = document.querySelector(q); return b && !b.disabled; }, `#geste [data-a="${a}"]`, id + k + ' ' + a); await J.clic(`#geste [data-a="${a}"]`); };
        if (id === 'foret' && k === 1) { for (const a of [0, 2, 1]) await act(a); await J.attendre(() => document.querySelectorAll('#geste .trois button').length === 3, null, 'la question'); await act(1); }
        else if (id === 'cloches' && k === 1) { for (const a of [0, 1, 2]) await act(a); await J.attendre(() => document.querySelector('#geste [data-a="encore"]'), null, 'la question'); await act(2); }
        else if (N.idees) { await act(0); await act('garder'); }
        else if (N.choix) await J.clic(`#choix [data-v="${N.bon}"]`);
        else { for (const c of String(N.bon)) await J.clic(`#clavier [data-c="${c}"]`); await J.clic('#clavier [data-c="OK"]'); }
        await J.attendre(() => document.getElementById('page').classList.contains('trouve') && !document.getElementById('feuille').hidden, null, 'trouvé ' + id + k); etapes++; await J.controle('trouvé ' + id + k); await J.clic(k < fin ? '[data-suite]' : '[data-promenade]');
      }
    }
    J.note(etapes + ' étapes');
  }
};
