(function (racine) { 'use strict'; var S = { LISTE: [] };
  ['balancoire','glisse'].forEach(function (id) { S.LISTE.push({ id: id, lieu: id, nom: id, signe: id, bouton: id, formule: 'f', sert: 's', vrai: 'v', niveaux: [0,1,2].map(function () { return { q: 'q', aide: 'a', histoire: 'h', bon: 1, unite: 'm', choix: [1,2,3] }; }) }); });
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Secrets = S;
})(this);
