// Le pinceau du panda, à 3 ans : de toutes petites étapes. Un seul trait à tracer, ou deux images et une seule question ; tout est dit à voix haute.
//   geste : un trait de base (m : « guide » le montre, « contour » laisse le chemin rouge) ; trace : un caractère d'un seul trait ;
//   image : « Où est la montagne ? », deux dessins ; pareil : le même caractère que le grand, parmi deux.
(function () {
  'use strict';
  var L = typeof module !== 'undefined' && module.exports ? require('./lecons.js') : window.LECONS;
  function geste(g) { return [{ t: 'geste', g: g, m: 'guide' }, { t: 'geste', g: g, m: 'contour' }]; }
  function image(c, autre) { return { t: 'image', c: c, autre: autre }; }
  function pareil(c, autre) { return { t: 'pareil', c: c, autre: autre }; }
  L.ETAPES['3'] = [
    { id: 'couche', titre: 'Le trait couché', sous: 'un grand trait', signe: '一', a: geste('heng').concat([pareil('一', '口')]) },
    { id: 'montagne', titre: 'La montagne', sous: '山', signe: '山', revus: ['山'], a: [image('山', '日'), pareil('山', '日'), image('山', '口')] },
    { id: 'debout', titre: 'Le trait debout', sous: 'de haut en bas', signe: '十', a: geste('shu').concat([pareil('十', '日')]) },
    { id: 'soleil', titre: 'Le soleil et la lune', sous: '日 月', signe: '日', revus: ['日', '月'], a: [image('日', '月'), image('月', '日'), pareil('日', '人'), pareil('月', '火')] },
    { id: 'glisse', titre: 'La glissade', sous: 'zou, vers le bas', signe: '人', a: geste('pie').concat([pareil('人', '山')]) },
    { id: 'feu', titre: 'Le feu et l’eau', sous: '火 水', signe: '火', revus: ['火', '水'], a: [image('火', '水'), image('水', '火'), pareil('火', '口'), pareil('水', '日')] },
    { id: 'point', titre: 'Le petit point', sous: 'une goutte d’encre', signe: '小', a: geste('dian').concat([pareil('口', '木')]) },
    { id: 'arbre', titre: 'L’arbre et le bonhomme', sous: '木 人', signe: '木', revus: ['木', '人'], a: [image('木', '人'), image('人', '木'), pareil('木', '口'), { t: 'trace', c: '一', m: 'contour' }] }
  ];
  if (typeof module !== 'undefined' && module.exports) module.exports = L;
})();
