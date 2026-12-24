// Le pinceau du panda, la suite pour les grands (CM1 à 6e) : 74 caractères de plus et douze missions où il faut réfléchir :
// caractères qui s'additionnent, clés, nombres, mots à deviner, pièges, familles de sons, tons, phrases, mots compteurs, petite histoire.
// Tout est relu et contrôlé par verifier.js (pinyin, tons, traits, une seule bonne réponse, une aide après chaque erreur).
(function () {
  'use strict';
  var L = typeof module !== 'undefined' && module.exports ? require('./lecons.js') : window.LECONS;

  // caractère pinyin ton traits aide « à la française » : sens ; avec l'article (pour les consignes). Ton 0 : le ton neutre, léger, sans accent.
  L.GRANDS = [
    '林 lín 2 8 line : bois ; le petit bois', '森 sēn 1 12 senn : forêt ; la forêt', '明 míng 2 8 ming : clair ; le mot « clair »', '休 xiū 1 6 siou : se reposer ; le mot « se reposer »', '男 nán 2 7 nane : homme ; l’homme',
    '力 lì 4 2 li : force ; la force', '从 cóng 2 4 tsong : suivre ; le mot « suivre »', '众 zhòng 4 6 djong : foule ; la foule', '尖 jiān 1 6 djiène : pointu ; le mot « pointu »',
    '河 hé 2 8 heu : rivière ; la rivière', '海 hǎi 3 10 haï : mer ; la mer', '湖 hú 2 12 hou : lac ; le lac', '草 cǎo 3 9 tsao : herbe ; l’herbe', '打 dǎ 3 5 da : frapper ; le mot « frapper »', '推 tuī 1 11 touei : pousser ; le mot « pousser »',
    '说 shuō 1 9 chouo : parler ; le mot « parler »', '话 huà 4 8 houa : parole ; la parole', '她 tā 1 6 ta : elle ; le mot « elle »', '吃 chī 1 6 tcheu : manger ; le mot « manger »', '喝 hē 1 12 heu : boire ; le mot « boire »', '想 xiǎng 3 13 siang : penser ; le mot « penser »',
    '百 bǎi 3 6 baï : cent ; le cent', '星 xīng 1 9 sing : étoile ; l’étoile', '期 qī 1 12 tchi : période ; la période',
    '电 diàn 4 5 diène : électricité ; l’électricité', '脑 nǎo 3 10 nao : cerveau ; le cerveau', '影 yǐng 3 15 ying : ombre ; l’ombre', '飞 fēi 1 3 feï : voler ; le mot « voler »', '机 jī 1 6 dji : machine ; la machine', '冰 bīng 1 6 bing : glace ; la glace', '箱 xiāng 1 15 siang : boîte ; la boîte',
    '太 tài 4 4 taï : trop ; le mot « trop »', '犬 quǎn 3 4 tchuène : chien ; le chien', '午 wǔ 3 4 ou : midi ; midi', '入 rù 4 2 jou : entrer ; le mot « entrer »', '本 běn 3 5 benn : racine ; la racine', '末 mò 4 5 mouo : fin ; la fin', '未 wèi 4 5 oueï : pas encore ; « pas encore »',
    '青 qīng 1 8 tching : vert ou bleu ; le vert-bleu', '清 qīng 1 11 tching : limpide ; le mot « limpide »', '晴 qíng 2 12 tching : ciel dégagé ; le ciel dégagé', '请 qǐng 3 10 tching : s’il te plaît ; « s’il te plaît »', '情 qíng 2 11 tching : sentiment ; le sentiment',
    '吗 ma 0 6 ma : est-ce que ? ; le mot qui pose la question', '方 fāng 1 4 fang : carré ; le carré', '房 fáng 2 8 fang : logement ; le logement', '放 fàng 4 8 fang : poser ; le mot « poser »', '蚂 mǎ 3 9 ma : fourmi ; la fourmi',
    '买 mǎi 3 6 maï : acheter ; le mot « acheter »', '卖 mài 4 8 maï : vendre ; le mot « vendre »', '糖 táng 2 16 tang : bonbon ; le bonbon', '汤 tāng 1 6 tang : soupe ; la soupe',
    '是 shì 4 9 cheu : être ; le mot « être »', '不 bù 4 4 bou : ne… pas ; le mot « ne… pas »', '有 yǒu 3 6 yo-ou : avoir ; le mot « avoir »', '没 méi 2 7 meï : pas, sans ; le « pas » qui va avec « avoir »',
    '只 zhī 1 5 djeu : pour les animaux ; le mot qui compte les animaux', '张 zhāng 1 7 djang : pour ce qui est plat ; le mot qui compte ce qui est plat', '条 tiáo 2 7 tiao : pour ce qui est long ; le mot qui compte ce qui est long', '个 gè 4 3 gueu : pour les gens ; le mot qui compte les gens',
    '两 liǎng 3 7 liang : deux (pour compter) ; le « deux » qui compte', '书 shū 1 4 chou : livre ; le livre', '纸 zhǐ 3 7 djeu : papier ; le papier',
    '的 de 0 8 deu : de (à qui ?) ; le petit mot « de »', '谁 shéi 2 10 cheï : qui ; le mot « qui »', '什 shén 2 4 chenn : quoi (début) ; le début du mot « quoi »', '么 me 0 3 meu : quoi (fin) ; la fin du mot « quoi »', '也 yě 3 3 yé : aussi ; le mot « aussi »',
    '今 jīn 1 4 djine : à présent ; le mot « à présent »', '在 zài 4 6 dzaï : être à ; le mot « être à »', '家 jiā 1 10 djia : maison ; la maison', '看 kàn 4 9 kane : regarder ; le mot « regarder »', '茶 chá 2 9 tcha : thé ; le thé', '来 lái 2 7 laï : venir ; le mot « venir »'
  ].map(function (l) {
    var m = /^(\S) (\S+) (\d) (\d+) (\S+) : (.+?) ; (.+)$/.exec(l);
    return { c: m[1], p: m[2], t: +m[3], n: +m[4], aide: m[5], s: m[6], le: m[7] };
  });
  L.GRANDS.forEach(function (k) { L.CAR[k.c] = k; });
  var O = { '明': 'Le soleil 日 et la lune 月, ensemble.', '休': 'Une personne 人, contre un arbre 木.', '男': 'Un champ 田 et de la force 力.', '本': 'Un arbre 木, et un trait qui montre la racine.', '卖': 'C’est 买, « acheter », avec 十 au-dessus.',
    '看': 'Une main 手 au-dessus d’un œil 目 : on regarde au loin.', '晴': 'Le soleil 日 pour le sens, 青 pour le son.', '请': 'La parole pour le sens, 青 pour le son.', '河': 'À gauche, trois gouttes d’eau.', '草': 'En haut, deux brins d’herbe.', '太': 'Le caractère 大, « grand », avec un point en dessous.' };
  Object.keys(O).forEach(function (c) { L.CAR[c].o = O[c]; });

  // Les mots : pinyin et sens. Les mots des premières étapes (L.MOTS) servent aussi.
  L.MOTS_GRANDS = {};
  ('明天 míngtiān demain|电脑 diànnǎo l’ordinateur|电话 diànhuà le téléphone|电影 diànyǐng le film|飞机 fēijī l’avion|手机 shǒujī le téléphone portable|冰箱 bīngxiāng le réfrigérateur|电车 diànchē le tramway|海马 hǎimǎ l’hippocampe|河马 hémǎ l’hippopotame|' +
    '星期 xīngqī la semaine|三月 sānyuè mars|五月 wǔyuè mai|十二月 shí’èryuè décembre|星期一 xīngqīyī lundi|星期三 xīngqīsān mercredi|星期四 xīngqīsì jeudi|没有 méiyǒu ne pas avoir|什么 shénme quoi|今天 jīntiān aujourd’hui|青草 qīngcǎo l’herbe verte|看书 kànshū lire un livre|下雨 xiàyǔ il pleut')
    .split('|').forEach(function (l) { var m = /^(\S+) (\S+) (.+)$/.exec(l); L.MOTS_GRANDS[m[1]] = { p: m[2], s: m[3] }; });

  /* Les questions.
   *   d : la consigne ; m : ce qu'on montre en grand (l'espace sépare les mots) ; cle : la clé du caractère est peinte en rouge ; lex : un petit lexique sous la phrase
   *   c : les réponses, la bonne en premier (elles sont mélangées à l'écran) ; ou o : les pièces à poser dans l'ordre (libre : dans n'importe quel ordre), avec l : les pièces en trop
   *   res : le caractère que donnent les pièces ; a : l'aide après une erreur ; r : ce qu'il faut retenir.   {pinyin} est coloré selon son ton ; {1} à {4} dessinent un ton. */
  L.ETAPES['9'] = [
    { id: 'additions', titre: 'Les caractères s’additionnent', sous: '日 + 月 = ?', signe: '明', age: 9, lecon: ['木', '日', '月', '人', '田', '力', '小', '大'], ditLecon: 'Voici huit pièces. En les assemblant, on fabrique d’autres caractères : à toi de deviner lesquels !',
      neufs: ['林', '森', '明', '休', '男', '力', '从', '众', '尖'], ecrire: ['明', '休', '男'], q: [
        { d: 'Un seul 木 est un arbre. Que veulent dire deux arbres côte à côte ?', m: '林', c: ['un petit bois', 'une chaise', 'une feuille'], a: 'Plusieurs arbres au même endroit : qu’est-ce que ça fait ?', r: '林 {lín}, c’est un petit bois : plusieurs arbres ensemble.' },
        { d: 'Et la forêt la plus épaisse, avec le plus d’arbres : lequel est-ce ?', c: ['森', '林', '休'], a: 'Compte les arbres dans chaque caractère.', r: 'Trois arbres : 森 {sēn}, la forêt profonde.' },
        { d: 'Le soleil et la lune brillent tous les deux. Fabrique le caractère qui veut dire « clair ».', o: ['日', '月'], l: ['木', '口', '田'], libre: 1, res: '明', a: 'Il faut le soleil et la lune.', r: '日 + 月 = 明 {míng} : clair, lumineux.' },
        { d: 'À gauche, une personne (toute mince). À droite, un arbre. Que fait-elle, adossée au tronc ?', m: '休', c: ['elle se repose', 'elle nage', 'elle écrit'], a: 'Imagine une longue marche, puis un arbre et son ombre…', r: '休 {xiū} : se reposer. La personne 人 devient mince quand elle se met à gauche.' },
        { d: 'Autrefois, on disait « l’homme » avec un champ et de la force. Fabrique ce caractère.', o: ['田', '力'], l: ['日', '火', '女'], libre: 1, res: '男', a: 'Cherche le champ, avec ses quatre carrés, et la force.', r: '田 + 力 = 男 {nán} : l’homme.' },
        { d: 'En haut 小, petit. En bas 大, grand. Quelle forme est petite en haut et grande en bas ?', m: '尖', c: ['pointu', 'rond', 'plat'], a: 'Pense au sommet d’une montagne ou au bout d’un crayon taillé.', r: '尖 {jiān} : pointu. Petit en haut, grand en bas !' },
        { d: 'Une personne marche derrière une autre. Que veut dire ce caractère ?', m: '从', c: ['suivre', 'dormir', 'tomber'], a: 'Regarde : deux fois 人, l’un derrière l’autre.', r: '从 {cóng} : suivre.' },
        { d: 'Deux personnes, c’est « suivre ». Et trois personnes ensemble ?', m: '众', c: ['la foule', 'le roi', 'la montagne'], a: 'C’est la même idée que les trois arbres de la forêt.', r: '众 {zhòng} : la foule. Trois fois la même chose, cela veut souvent dire « beaucoup ».' }
      ] },
    { id: 'cles', titre: 'Les clés du sens', sous: 'l’eau, la main, la parole', signe: '河', age: 9.3, cles: 1, ditLecon: 'La partie rouge s’appelle la clé. Elle donne une idée du sens.',
      lecon: [['海', 'l’eau'], ['花', 'l’herbe'], ['推', 'la main'], ['话', 'la parole'], ['喝', 'la bouche'], ['妈', 'la femme']], neufs: ['河', '海', '湖', '草', '打', '推', '说', '话', '她', '吃', '喝', '想'], ecrire: ['河', '草', '吃'], q: [
        { d: 'Regarde la clé rouge. Que peut vouloir dire ce caractère ?', m: '河', cle: 1, c: ['la rivière', 'la montagne', 'la maison'], a: 'Trois petites gouttes à gauche : c’est la clé de l’eau.', r: '河 {hé} : la rivière. Trois gouttes : il y a de l’eau là-dedans !' },
        { d: 'Et celui-ci ? Regarde bien sa clé, tout en haut.', m: '草', cle: 1, c: ['l’herbe', 'le nuage', 'le poisson'], a: 'Deux petits brins qui poussent : la clé des plantes.', r: '草 {cǎo} : l’herbe. La même clé coiffe 花, la fleur.' },
        { d: 'Cette clé est une main, 手, toute serrée. Que veut dire le caractère ?', m: '打', cle: 1, c: ['frapper', 'dormir', 'neiger'], a: 'Qu’est-ce qu’on fait avec la main ?', r: '打 {dǎ} : frapper. La clé de la main se trouve aussi dans 推, pousser.' },
        { d: 'Lequel veut dire « lac » ? Tu ne l’as jamais vu : aide-toi des clés.', c: ['湖', '说', '草'], a: 'Un lac, c’est plein d’eau. Cherche les trois gouttes.', r: '湖 {hú} : le lac.' },
        { d: 'Lequel veut dire « manger » ?', c: ['吃', '河', '打'], a: 'On mange avec la bouche 口.', r: '吃 {chī} : manger, avec la petite bouche 口 à gauche.' },
        { d: 'Lequel veut dire « parler » ?', c: ['说', '湖', '推'], a: 'Cherche la clé de la parole : un point, puis un coin.', r: '说 {shuō} : parler. Même clé que 话, la parole.' },
        { d: 'Un seul de ces caractères n’a pas la clé de l’eau. Lequel ?', c: ['话', '河', '海', '湖'], a: 'Cherche celui qui n’a pas les trois gouttes à gauche.', r: '话 {huà} a la clé de la parole. Les trois autres sont pleins d’eau.' },
        { d: '« Elle » se dit {tā}. Quel caractère l’écrit ?', c: ['她', '吃', '打'], a: 'Cherche la clé de la femme 女.', r: '她 {tā} : elle, avec 女 à gauche.' },
        { d: 'La clé est en bas : c’est 心, le cœur. Que veut dire ce caractère ?', m: '想', cle: 1, c: ['penser', 'courir', 'laver'], a: 'En Chine, on disait que les idées venaient du cœur.', r: '想 {xiǎng} : penser. Pour les anciens Chinois, on pensait avec le cœur !' }
      ] },
    { id: 'nombres', titre: 'Les grands nombres et les jours', sous: '二十三 … 三百', signe: '百', age: 9.6, lecon: ['十', '百', '星', '期', '月'], ditLecon: 'Pour dire vingt-trois, le chinois dit : deux, dix, trois. Et avec les nombres, on fait aussi les mois et les jours !',
      neufs: ['百', '星', '期'], ecrire: ['百', '星'], mots: ['星期', '十二月'], calculs: [['lire', 2], ['ecrire', 2], ['lire', 3], ['ecrire', 3]], q: [
        { d: 'Combien font 十五 plus 七 ?', m: '十五 + 七', c: ['二十二', '十二', '二十七'], a: '十五, c’est quinze ; 七, c’est sept.', r: 'Quinze plus sept, vingt-deux : 二十二, « deux-dix-deux ».' },
        { d: 'Combien font 七十 moins 七 ?', m: '七十 − 七', c: ['六十三', '七十三', '六十七'], a: '七十, c’est soixante-dix ; 七, c’est sept.', r: 'Soixante-dix moins sept, soixante-trois : 六十三.' },
        { d: '月 veut dire lune… et aussi mois. Les mois sont numérotés ! Quel mois est-ce ?', m: '五月', c: ['mai', 'mars', 'août'], a: '五, c’est cinq. Compte les mois : janvier, un ; février, deux…', r: '五月 {wǔyuè} : le mois cinq, mai.' },
        { d: 'Écris « décembre », le douzième mois.', o: ['十', '二', '月'], l: ['日', '三'], a: 'Le nombre douze d’abord (dix, deux), puis le mois.', r: '十二月 {shí’èryuè} : le mois douze.' },
        { d: '星期一, c’est lundi. Alors, quel jour est-ce ?', m: '星期四', c: ['jeudi', 'mardi', 'samedi'], a: 'Lundi porte le numéro un. Compte jusqu’à 四, quatre.', r: '星期四 {xīngqīsì} : le jour quatre de la semaine, jeudi.' },
        { d: 'Aujourd’hui, c’est 星期三. Quel jour sera-t-on dans deux jours ?', m: '星期三', c: ['星期五', '星期一', '星期二'], a: '三, c’est trois. Dans deux jours, ajoute deux.', r: 'Trois plus deux, cinq : 星期五, vendredi.' }
      ] },
    { id: 'devinettes', titre: 'Les mots à deviner', sous: '电 + 脑 = ?', signe: '电', age: 10, lecon: ['电', '脑', '话', '影', '飞', '机', '冰', '箱'], ditLecon: 'En chinois, deux caractères se tiennent la main pour faire un nouveau mot. Retiens ces huit-là, puis devine !',
      neufs: ['电', '脑', '影', '飞', '机', '冰', '箱'], ecrire: ['电', '飞', '机'], mots: ['电脑', '电话', '飞机'], q: [
        { d: 'Électricité + cerveau. Qu’est-ce que c’est ?', m: '电脑', c: ['l’ordinateur', 'l’orage', 'la lampe'], a: 'Une machine électrique qui calcule et qui se souvient, comme un cerveau.', r: '电脑 {diànnǎo} : l’ordinateur, un cerveau électrique.' },
        { d: 'Électricité + parole. Qu’est-ce que c’est ?', m: '电话', c: ['le téléphone', 'l’école', 'le secret'], a: 'Grâce à l’électricité, la parole va très loin…', r: '电话 {diànhuà} : le téléphone.' },
        { d: 'Électricité + ombre. Des ombres qui bougent sur un écran… Qu’est-ce que c’est ?', m: '电影', c: ['le film', 'la nuit', 'le parasol'], a: 'On s’assoit dans une grande salle noire pour en voir un.', r: '电影 {diànyǐng} : le film, des ombres électriques.' },
        { d: 'Fabrique le mot « avion » : une machine qui vole.', o: ['飞', '机'], l: ['电', '车', '鸟'], a: 'D’abord ce qu’elle fait, voler. Ensuite ce que c’est, une machine.', r: '飞机 {fēijī} : l’avion.' },
        { d: 'Fabrique le mot « réfrigérateur » : une boîte de glace.', o: ['冰', '箱'], l: ['水', '火', '机'], a: 'La glace d’abord, la boîte à la fin.', r: '冰箱 {bīngxiāng} : le réfrigérateur. Le mot principal vient toujours à la fin : c’est une boîte.' },
        { d: 'Main + machine. Qu’est-ce que c’est ?', m: '手机', c: ['le téléphone portable', 'le gant', 'l’avion'], a: 'Une machine que beaucoup de gens gardent dans la main.', r: '手机 {shǒujī} : le téléphone portable.' },
        { d: 'Le « cheval de rivière » : quel animal est-ce ?', m: '河马', c: ['l’hippopotame', 'le crocodile', 'la vache'], a: 'Il est énorme et passe ses journées dans la rivière. En grec aussi, son nom veut dire « cheval de fleuve ».', r: '河马 {hémǎ} : l’hippopotame. En grec, hippos est le cheval, et potamos le fleuve : la même idée !' },
        { d: 'Alors, quel mot veut dire « hippocampe », le petit cheval de la mer ?', c: ['海马', '河马', '火山'], a: 'Cherche la mer, 海, avec le cheval, 马.', r: '海马 {hǎimǎ} : l’hippocampe.' },
        { d: 'Fabrique le mot « tramway » : une voiture électrique… sur des rails.', o: ['电', '车'], l: ['火', '飞', '话'], a: 'L’électricité d’abord, la voiture à la fin.', r: '电车 {diànchē} : le tramway. Avec 火 devant, ce serait 火车, le train.' }
      ] },
    { id: 'pieges', titre: 'Les presque pareils', sous: '大 太 犬 天', signe: '犬', age: 10.3, lecon: ['太', '犬', '午', '入', '本', '末', '未'], ditLecon: 'Un point, un trait un peu plus long, et tout change ! Regarde bien ces caractères.',
      neufs: ['太', '犬', '午', '入', '本', '末', '未'], ecrire: ['犬', '太', '本'], q: [
        { d: 'Lequel veut dire « chien » ?', c: ['犬', '太', '大'], a: 'Pour le chien, le point est en haut, à droite.', r: '犬 {quǎn} : le chien. Avec le point en bas, c’est 太 {tài}, « trop ».' },
        { d: 'Lequel veut dire « midi » ?', c: ['午', '牛', '手'], a: 'Le trait debout de la vache dépasse en haut. Celui de midi, non.', r: '午 {wǔ} : midi. Si le trait dépasse en haut, c’est 牛, la vache.' },
        { d: 'Ajoute un seul trait à 日. Lequel peux-tu obtenir ?', c: ['白', '月', '口'], a: '日 a quatre traits. Celui que tu cherches en a donc cinq.', r: '白 {bái}, « blanc » : c’est 日 avec un petit trait sur la tête.' },
        { d: 'Ajoute un trait sur la tête de 白. Tu obtiens…', m: '白', c: ['cent', 'soleil', 'œil'], a: 'C’est aussi un nombre : dix fois dix.', r: '百 {bǎi} : cent.' },
        { d: 'Ajoute un petit trait en bas de l’arbre 木, pour montrer sa racine. Lequel est-ce ?', c: ['本', '末', '天'], a: 'Le petit trait est tout en bas du tronc.', r: '本 {běn} : la racine. Il sert aussi à compter les livres !' },
        { d: '« La fin » : c’est le bout de l’arbre, le trait du haut est le plus long. Lequel est-ce ?', c: ['末', '未', '本'], a: 'Compare les deux traits couchés : celui du haut doit être le plus long.', r: '末 {mò} : la fin. Dans 未 {wèi}, « pas encore », c’est le trait du bas le plus long.' },
        { d: 'Lequel veut dire « entrer » ?', c: ['入', '人', '八'], a: 'Dans « entrer », le trait de droite passe au-dessus de celui de gauche.', r: '入 {rù} : entrer. Dans 人, la personne, c’est le trait de gauche qui monte le plus haut.' },
        { d: 'Enlève le trait debout du roi 王. Que reste-t-il ?', m: '王', c: ['trois', 'deux', 'dix'], a: 'Regarde les traits couchés du roi, et compte-les.', r: 'Il reste 三, trois traits couchés !' }
      ] },
    { id: 'sons', titre: 'Les familles de sons', sous: '青 清 晴 请 情', signe: '青', age: 10.6, lecon: [['青', 'la famille « qing »'], ['方', 'la famille « fang »'], ['马', 'la famille « ma »']], ditLecon: 'Beaucoup de caractères ont deux morceaux : la clé donne le sens, l’autre donne le son. Voici trois morceaux qui donnent leur son.',
      neufs: ['青', '清', '晴', '请', '情', '吗', '方', '房', '放', '蚂'], ecrire: ['青', '请', '晴'], q: [
        { d: 'La clé de l’eau, et 青 pour le son. Comment est l’eau ?', m: '清', cle: 1, c: ['limpide', 'brûlante', 'salée'], a: 'C’est une eau si propre qu’on voit le fond.', r: '清 {qīng} : limpide. 青 lui donne son son, qing.' },
        { d: 'Ils se disent tous « qing ». Lequel veut dire « il fait beau, le ciel est dégagé » ?', c: ['晴', '清', '请'], a: 'Quand il fait beau, on voit… 日 !', r: '晴 {qíng} : le ciel est dégagé. La clé est le soleil 日.' },
        { d: 'Et lequel veut dire « s’il te plaît » ?', c: ['请', '晴', '情'], a: 'C’est quelque chose que l’on dit : cherche la clé de la parole.', r: '请 {qǐng} : s’il te plaît. La clé est la parole.' },
        { d: 'Et lequel veut dire « sentiment » ?', c: ['情', '清', '请'], a: 'Les sentiments viennent du cœur. À gauche, le cœur 心 se tient debout : un trait et deux petits points.', r: '情 {qíng} : le sentiment. La clé est le cœur, debout.' },
        { d: 'Regarde le morceau de droite. Comment peut se dire ce caractère ?', m: '房', c: ['{fáng}', '{shān}', '{mǐ}'], a: 'En bas, on reconnaît 方 {fāng}.', r: '房 {fáng} : le logement. 方 donne le son ; seul le ton change.' },
        { d: '放 se dit {fàng}. Quel morceau donne le son ?', m: '放', c: ['方', '木', '山'], a: 'Cherche le morceau de gauche.', r: '方 {fāng} donne le son de 放 {fàng}, « poser ».' },
        { d: 'La clé est un insecte, 虫. 马 donne seulement le son. Quel animal est-ce ?', m: '蚂', cle: 1, c: ['la fourmi', 'le cheval', 'le poisson'], a: 'C’est un tout petit animal : la clé dit le sens. Le cheval ne prête que sa voix.', r: '蚂 {mǎ} sert à écrire « fourmi ». 马 n’est là que pour le son.' },
        { d: '妈 {mā}, maman. 蚂 {mǎ}, fourmi. 吗 {ma}, le mot des questions. Quel morceau se cache dans les trois ?', m: '妈 蚂 吗', c: ['马', '女', '口'], a: 'Regarde à droite de chacun.', r: '马 {mǎ}, le cheval : il donne le son « ma » aux trois.' }
      ] },
    { id: 'tons', titre: 'Les pièges des tons', sous: '买 ou 卖 ?', signe: '买', age: 11, lecon: ['买', '卖', '汤', '糖'], ditLecon: 'Même son, autre musique, autre sens ! Acheter et vendre, soupe et bonbon : écoute la différence.',
      neufs: ['买', '卖', '汤', '糖'], ecrire: ['买', '卖'], tons: ['买', '卖', '糖'], q: [
        { d: 'Tu veux un bonbon, pas une soupe. Sur « tang », ta voix…', c: ['monte {2}', 'reste plate {1}', 'tombe {4}'], a: 'Le bonbon, c’est {táng}. Regarde dans quel sens va l’accent.', r: '糖 {táng} monte : le bonbon. 汤 {tāng} reste plat : la soupe.' },
        { d: 'La marchande dit : « Je vends ! » Comment prononce-t-elle « mai » ?', c: ['{mài}', '{mǎi}'], a: 'L’autre veut dire « acheter » : il descend, puis remonte.', r: '卖 {mài} : vendre, la voix tombe. 买 {mǎi} : acheter, la voix se creuse.' },
        { d: 'L’accent se pose sur une seule voyelle : d’abord sur a ou e, s’il y en a. Lequel est bien écrit ?', c: ['{hǎo}', '{haǒ}'], a: 'Il y a un a dans « hao ».', r: '{hǎo} : c’est toujours le a qui porte l’accent.' },
        { d: 'Sans a, sans e, et sans « ou », c’est la dernière voyelle qui porte l’accent. Lequel est bien écrit ?', c: ['{liù}', '{lìu}'], a: 'Quelle est la dernière voyelle de « liu » ?', r: '{liù}, six : l’accent est sur le u, la dernière voyelle.' },
        { d: 'Quand deux tons creux se suivent, le premier se met à monter. Comment entend-on 你好 {nǐ hǎo} ?', c: ['{ní hǎo}', '{nì hǎo}', '{nī hǎo}'], a: 'Le premier doit monter, comme quand on demande « quoi ? ».', r: 'On écrit {nǐ hǎo}, mais on entend {ní hǎo}.' },
        { d: 'Dans lequel de ces mots y a-t-il deux tons creux de suite ?', c: ['海马 {hǎimǎ}', '火车 {huǒchē}', '中国 {Zhōngguó}'], a: 'Le ton creux est un petit accent en forme de vallée : il en faut deux.', r: '海马 : deux creux. Le premier monte donc quand on le dit : {hái mǎ}.' },
        { d: 'Quelle est la musique de 中国 {Zhōngguó}, la Chine ?', c: ['plat, puis montant {1} {2}', 'montant, puis plat {2} {1}', 'deux fois tombant {4} {4}'], a: 'Lis les deux accents, l’un après l’autre.', r: '中国 {Zhōngguó} : la voix reste plate, puis monte.' }
      ] },
    { id: 'phrases', titre: 'Les premières phrases', sous: '猫 吃 鱼', signe: '是', age: 11.3, lecon: ['我', '你', '是', '不', '有', '没', '吃', '喝', '吗'], ditLecon: 'Une phrase chinoise, c’est simple : qui, puis fait quoi, puis quoi. Et les verbes ne changent jamais !',
      neufs: ['是', '不', '有', '没'], ecrire: ['是', '不', '有'], mots: ['没有'], q: [
        { d: 'Écris : « J’aime maman. »', o: ['我', '爱', '妈妈'], l: ['你'], a: 'Comme en français : moi, aimer, maman.', r: 'Qui, puis le verbe, puis quoi.' },
        { d: 'Qui mange qui ?', m: '猫 吃 鱼', lex: '猫 吃 鱼', c: ['Le chat mange le poisson.', 'Le poisson mange le chat.', 'Le chat voit le poisson.'], a: 'Celui qui mange est avant le verbe 吃.', r: 'L’ordre dit tout : change l’ordre, et c’est le poisson qui mange !' },
        { d: 'Écris : « Le poisson ne mange pas le chat. »', o: ['鱼', '不', '吃', '猫'], l: ['喝'], a: 'Celui qui agit d’abord. Puis 不, juste avant le verbe.', r: '不 {bù} se met juste avant le verbe pour dire « ne… pas ».' },
        { d: 'Écris la question : « Tu bois de l’eau ? »', o: ['你', '喝', '水', '吗'], l: ['吃'], a: 'La phrase ne change pas : toi, boire, eau. Et 吗 vient tout à la fin.', r: 'Ajoute 吗 {ma} à la fin, et ta phrase devient une question.' },
        { d: 'Que dit cette phrase ?', m: '我 不 是 国王', lex: '是 国王', c: ['Je ne suis pas le roi.', 'Je suis le roi.', 'Es-tu le roi ?'], a: 'As-tu vu 不, juste avant le verbe ?', r: '不 + 是 : « ne pas être ».' },
        { d: 'Avec « avoir », 不 est interdit : on dit 没. Comment dit-on « Je n’ai pas de chat » ?', c: ['我 没 有 猫', '我 不 有 猫', '我 有 猫'], a: 'Il faut 没 juste avant 有.', r: '没有 {méiyǒu} : ne pas avoir. C’est le seul verbe qui refuse 不 !' },
        { d: 'Que demande-t-on ?', m: '你 有 马 吗 ?', lex: '有 马 吗', c: ['As-tu un cheval ?', 'Es-tu un cheval ?', 'Tu n’as pas de cheval.'], a: '有, c’est avoir. 吗 pose une question.', r: '你有马吗 : « toi avoir cheval, est-ce que ? »' },
        { d: 'Écris : « Je ne bois pas de soupe. »', o: ['我', '不', '喝', '汤'], l: ['没', '吃'], a: '不 va juste avant le verbe. Et la soupe, ici, on la boit !', r: '不 devant tous les verbes, 没 devant 有.' }
      ] },
    { id: 'compteurs', titre: 'Les mots qui comptent', sous: '三 本 书', signe: '两', age: 11.6, ditLecon: 'En français, on dit « une feuille de papier ». En chinois, il faut toujours un petit mot de ce genre entre le nombre et la chose.',
      lecon: [['只', 'beaucoup d’animaux'], ['本', 'les livres'], ['张', 'ce qui est plat'], ['条', 'ce qui est long et souple'], ['个', 'les gens'], ['两', '« deux », pour compter']], neufs: ['只', '张', '条', '个', '两', '书', '纸'], ecrire: ['只', '两', '书'], q: [
        { d: 'Trois livres : quel mot manque ?', m: '三 ? 书', lex: '书', c: ['本', '只', '条'], a: 'Quel mot compte les livres ?', r: '三本书 {sān běn shū} : trois livres.' },
        { d: 'Une feuille de papier : quel mot manque ?', m: '一 ? 纸', lex: '纸', c: ['张', '个', '本'], a: 'Une feuille, c’est tout plat.', r: '一张纸 : une feuille de papier.' },
        { d: 'Une rivière : quel mot manque ?', m: '一 ? 河', lex: '河', c: ['条', '张', '只'], a: 'Une rivière, c’est long et souple, comme un ruban.', r: '一条河 : une rivière. On compte aussi les poissons avec 条.' },
        { d: 'Un ami : quel mot manque ?', m: '一 ? 朋友', lex: '朋友', c: ['个', '本', '张'], a: 'Un ami, c’est une personne.', r: '一个朋友 : un ami. 个 sert pour les gens et pour beaucoup d’autres choses.' },
        { d: 'Devant un mot compteur, « deux » ne se dit pas 二 mais 两. Lequel veut dire « deux chats » ?', c: ['两只猫', '二只猫', '两本猫'], a: 'Il faut 两, puis le mot qui compte les animaux.', r: '两只猫 {liǎng zhī māo} : deux chats.' },
        { d: 'Écris : « cinq oiseaux ».', o: ['五', '只', '鸟'], l: ['本', '条'], a: 'Le nombre, le mot compteur des animaux, puis l’oiseau.', r: 'Nombre + mot compteur + chose.' },
        { d: 'Un seul ne se compte pas avec 条. Lequel ?', c: ['书', '河', '鱼'], a: '条 compte ce qui est long et souple.', r: '书, le livre, se compte avec 本.' },
        { d: 'Écris : « J’ai deux livres. »', o: ['我', '有', '两', '本', '书'], l: ['二', '只'], a: 'Moi, avoir, deux (celui qui compte), le mot des livres, livre.', r: '我有两本书 : le mot compteur est obligatoire, même dans une phrase.' }
      ] },
    { id: 'questions', titre: 'Qui ? Quoi ? À qui ?', sous: '谁 什么 的', signe: '谁', age: 12, lecon: ['的', '谁', '什么', '也', '是', '吃'], ditLecon: 'En chinois, le mot de question prend tout simplement la place de la réponse. Regarde ces petits mots.',
      neufs: ['的', '谁', '什', '么', '也'], ecrire: ['的', '也'], mots: ['什么'], q: [
        { d: 'Écris « mon chat » : le chat de moi, à l’envers du français.', o: ['我', '的', '猫'], l: ['你', '是'], a: 'Celui à qui c’est, puis 的, puis la chose.', r: '我的猫 {wǒ de māo} : 的 relie le propriétaire à la chose.' },
        { d: 'Qu’est-ce que c’est ?', m: '妈妈 的 书', lex: '妈妈 的 书', c: ['le livre de maman', 'la maman du livre', 'maman lit'], a: 'Le propriétaire vient d’abord ; la chose vient à la fin.', r: 'En chinois, la chose dont on parle est à la fin : 书, le livre.' },
        { d: 'Écris : « Qui mange le poisson ? »', o: ['谁', '吃', '鱼'], l: ['什么', '吗'], a: 'Mets 谁 à la place de celui qui mange. Pas besoin de 吗.', r: '谁 {shéi} prend la place de la personne. Avec 谁, on n’ajoute pas 吗.' },
        { d: 'Écris : « Tu manges quoi ? »', o: ['你', '吃', '什么'], l: ['谁', '吗'], a: 'La réponse serait « je mange du riz » : 什么 prend la place du riz.', r: '你吃什么 : le mot de question reste à la place de la réponse.' },
        { d: 'On te demande ceci. Quelle est la bonne réponse ?', m: '你 喝 什么 ?', lex: '喝 什么', c: ['我 喝 水', '我 吃 米', '我 是 你'], a: 'La question parle de 喝, boire.', r: 'On remplace 什么 par la réponse : 水.' },
        { d: 'Écris : « Moi aussi, j’aime maman. »', o: ['我', '也', '爱', '妈妈'], l: ['不'], a: '也, « aussi », se glisse juste avant le verbe.', r: '也 {yě} se met avant le verbe, comme 不.' },
        { d: 'À qui est le livre ? Lis bien.', m: '你 的 书 , 不 是 我 的 书', lex: '你 的 书 不 是 我', c: ['à toi', 'à moi', 'à maman'], a: 'Regarde ce que 不 vient nier : « ce n’est pas… »', r: '« Ton livre, pas mon livre » : il est à toi.' },
        { d: 'Que demande-t-on ?', m: '谁 的 猫 ?', lex: '谁 的 猫', c: ['À qui est le chat ?', 'Où est le chat ?', 'Qui aime le chat ?'], a: '谁 + 的 : « de qui ».', r: '谁的 : « de qui », donc « à qui ».' }
      ] },
    { id: 'histoire', titre: 'Le thé du panda', sous: 'lire une histoire', signe: '茶', age: 12.3, lecon: ['今天', '下雨', '在', '家', '看书', '来', '茶', '说'], ditLecon: 'Voici les mots d’une petite histoire. Regarde-les bien : tu vas la lire tout seul, phrase après phrase !',
      neufs: ['今', '在', '家', '看', '茶', '来'], ecrire: ['在', '看', '茶'], mots: ['今天', '看书'], q: [
        { d: 'L’histoire commence. Quel temps fait-il ?', m: '今天 下雨', c: ['Il pleut.', 'Il fait beau.', 'Il neige.'], a: '雨 : des gouttes sous un nuage.', r: '今天下雨 : aujourd’hui, il pleut.', garde: 1 },
        { d: 'Où est le petit chat ?', m: '小 猫 在 家', lex: '在 家', c: ['à la maison', 'dans la rivière', 'sur la montagne'], a: '在 dit où l’on est ; 家 est l’endroit.', r: '小猫在家 : le petit chat est à la maison.', garde: 1 },
        { d: 'Que fait-il ?', m: '小 猫 看书', lex: '看书', c: ['Il lit un livre.', 'Il boit du thé.', 'Il dort.'], a: '看, regarder, avec 书, le livre.', r: '看书 : « regarder un livre », c’est lire.', garde: 1 },
        { d: 'Qui arrive ?', m: '熊猫 来 小 猫 的 家', lex: '熊猫 来 家 的', c: ['le panda', 'un autre chat', 'maman'], a: '熊猫 : « ours-chat ». Qui est-ce ?', r: '熊猫来小猫的家 : le panda vient à la maison du petit chat.', garde: 1 },
        { d: 'Le panda parle. Que veut-il ?', m: '熊猫 说 : 你 有 茶 吗 ?', lex: '说 有 茶 吗', c: ['du thé', 'un livre', 'du riz'], a: 'Cherche le mot juste après 有, avoir.', r: '« As-tu du thé ? »', garde: 1 },
        { d: 'Le chat répond. A-t-il du thé ?', m: '我 没有 茶 , 我 有 水', lex: '没有 茶 有 水', c: ['Non, il a de l’eau.', 'Oui, il a du thé.', 'Non, il n’a rien.'], a: '没有 : ne pas avoir. Et ensuite, 我有…', r: '« Je n’ai pas de thé, j’ai de l’eau. »', garde: 1 },
        { d: 'Alors, que va boire le panda chez le petit chat ? Réfléchis bien.', c: ['水', '茶', '雨'], a: 'Relis dans ta tête : le chat n’a pas de thé. Qu’est-ce qu’il a ?', r: 'De l’eau, 水 ! Tu as lu toute une histoire en chinois.', garde: 1 },
        { d: 'Raconte : « Le panda boit de l’eau. »', o: ['熊猫', '喝', '水'], l: ['茶', '看'], a: 'Qui, puis le verbe, puis quoi.', r: '熊猫喝水. Fin de l’histoire !', garde: 1 }
      ] },
    { id: 'maitre', titre: 'L’épreuve du grand maître', sous: 'tout mélangé, de mémoire', signe: '国', age: 12.6, examen: ['cles', 'devinettes', 'pieges', 'sons', 'tons', 'phrases', 'compteurs', 'questions'], ecrireMots: ['明天', '飞机', '青草', '看书'], mots: ['明天', '青草', '看书'] }
  ];

  /* ---------- les nombres : fabriqués à chaque partie ---------- */
  var CH = ' 一二三四五六七八九';
  function chiffres(n) { var c = Math.floor(n / 100), d = Math.floor(n / 10) % 10, u = n % 10; return (c ? CH[c] + '百' : '') + (d ? CH[d] + '十' : '') + (u ? CH[u] : ''); }
  // t chiffres, tous différents, sans zéro ni un : pas de piège que l'on n'a pas expliqué
  function tirage(t, alea) { var l = [2, 3, 4, 5, 6, 7, 8, 9], n = 0; while (t--) n = n * 10 + l.splice(Math.floor(alea() * l.length), 1)[0]; return n; }
  function mots(n) { var c = Math.floor(n / 100), d = Math.floor(n / 10) % 10, u = n % 10; return (c ? c + ' centaines, ' : '') + d + ' dizaines et ' + u; }
  function calcul(sorte, n) {
    var s = String(n), l = s.length, dit = Array.from(chiffres(n)).map(function (c) { return L.CAR[c].s; }).join('-');
    if (sorte === 'lire') return { d: 'Quel nombre est-ce ?', m: chiffres(n), c: [s, l === 2 ? s[1] + s[0] : s[0] + s[2] + s[1], l === 2 ? s[0] + '10' + s[1] : s[1] + s[0] + s[2]], a: 'Lis dans l’ordre : ' + dit + '. ' + (l === 3 ? 'Le chiffre d’avant 百 dit les centaines, celui d’avant 十 les dizaines.' : 'Le chiffre d’avant 十 dit combien il y a de dizaines.'), r: chiffres(n) + ' : ' + dit + ', donc ' + s + '.' };
    return { d: 'Écris ' + s + ' en chinois.', o: Array.from(chiffres(n)), l: l === 2 ? ['百', CH[[2, 3, 4].filter(function (x) { return s.indexOf(x) < 0; })[0]]] : [CH[[2, 3, 4, 5].filter(function (x) { return s.indexOf(x) < 0; })[0]]], a: s + ', c’est ' + mots(n) + '.', r: s + ' se dit ' + dit + '.' };
  }
  L.calcul = calcul; L.chiffres = chiffres;

  /* ---------- dérouler une mission : apprendre, réfléchir, écrire, réfléchir encore, écrire de mémoire ---------- */
  function melange(a, alea) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(alea() * (i + 1)), x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  L.deroulerGrand = function (e, aRevoir, alea) {
    alea = alea || Math.random; var A = [], Q = [], moitie, combien = 7;
    if (e.examen) {
      e.examen.forEach(function (id) { var x = L.ETAPES['9'].filter(function (y) { return y.id === id; })[0]; Q.push({ t: 'q', m: id, i: Math.floor(alea() * x.q.length) }); });
      Q = melange(Q, alea);
      e.ecrireMots.forEach(function (w, i) { A.push(Q[2 * i], Q[2 * i + 1]); Array.from(w).forEach(function (c) { A.push({ t: 'trace', c: c, m: 'memoire', mot: w }); }); });
      return A;
    }
    if (e.lecon) A.push({ t: 'lecon', m: e.id });
    var suivi = e.q.some(function (q) { return q.garde; }), pris = e.q.map(function (q, i) { return i; });
    if (e.calculs) e.calculs.forEach(function (k) { Q.push({ t: 'calcul', s: k[0], n: tirage(k[1], alea) }); });
    if (!suivi && !e.calculs && pris.length > combien) pris = melange(pris, alea).slice(0, combien).sort(function (a, b) { return a - b; });   // les questions vont de la plus simple à la plus difficile
    pris.forEach(function (i) { Q.push({ t: 'q', m: e.id, i: i }); });
    moitie = suivi ? Q.length : Math.ceil(Q.length / 2);
    A = A.concat(Q.slice(0, moitie)); e.ecrire.forEach(function (c) { A.push({ t: 'trace', c: c, m: 'demo' }); });
    (e.tons || []).forEach(function (c) { A.push({ t: 'ton', c: c }); });
    A = A.concat(Q.slice(moitie)); melange(e.ecrire, alea).forEach(function (c) { A.push({ t: 'trace', c: c, m: 'memoire' }); });
    aRevoir(1, e.ecrire).forEach(function (c) { A.push({ t: 'trace', c: c, m: 'memoire', revu: true }); });
    return A;
  };
  L.question = function (a) { return a.t === 'calcul' ? calcul(a.s, a.n) : L.ETAPES['9'].filter(function (e) { return e.id === a.m; })[0].q[a.i]; };
  if (typeof module !== 'undefined' && module.exports) module.exports = L;
})();
