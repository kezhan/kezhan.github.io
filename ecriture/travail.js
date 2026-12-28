// Le regard du juge et du maître, à côté de la page : pendant que l'enfant lève le doigt, on compare déjà ; quand il touche « C'est écrit », la réponse est prête.
// En calligraphie (plume), les traits viennent avec leur épaisseur. Rien ne sort de l'appareil. Si ce fichier ne peut pas démarrer (vieux navigateur, page ouverte sans serveur), ecriture.js fait le même calcul lui-même.
'use strict';
self.window = self; self.LettresEcrites = null;
var v = self.location.search; importScripts('cursive.js', 'regard.js', 'lettres.js' + v, 'juge.js' + v, 'maitre.js' + v);
self.onmessage = function (e) {
  var d = e.data, r = { id: d.id }; try { if (d.plume) { r.R = self.Maitre.calligraphie(d.traits, d.txt, { langue: d.langue, plume: d.plume }); r.v = r.R.verdict; delete r.R.verdict; delete r.v.detail; self.postMessage(r); return; } var j = self.Juge.mot(d.traits, d.txt, { langue: d.langue, detail: true }); r.R = self.Maitre.regarde(d.traits, d.txt, { langue: d.langue, verdict: j }); delete r.R.verdict; delete j.detail; r.v = j; } catch (x) { r.rate = true; } self.postMessage(r);
};
