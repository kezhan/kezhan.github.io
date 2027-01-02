/* The panda's brush (jeu-chinois). The Chinese and its pinyin never change; only the French becomes English.
 * Une phrase qui contient des caractères s'écrit ici comme dans le jeu (grands.js), caractères et {pinyin} compris : P en fait les formes que le jeu montre
 * (un caractère est un dessin, donc une balise <1/>) et celles qu'il dit (coupée autour du chinois s'il a une voix chinoise, avec la prononciation approchée sinon).
 * L'anglais garde les caractères dans le même ordre que le français. SONS : caractère, pinyin, aide « à la française », aide à l'anglaise. */
(function () {
  var T = {}, faits = [], SONS = {}, PAR = {};
  var pinyins = [];      // du pinyin dans l'anglais : ses accents ne sont pas du français
  function mets(k, v) { if (!(k in T)) T[k] = v; }
  function fait(k, v) { k = k.replace(/\s+/g, ' ').trim(); if (k && !(k in T)) { T[k] = v.replace(/\s+/g, ' ').trim(); if (/[éèàù]/.test(v)) pinyins.push(k); faits.push('^' + k.replace(/'/g, '’').replace(/[.*+?^${}()|[\]\\]/g, '\\$&') + '$'); } }

  ('一 yī i ee|二 èr eur ar|三 sān sane san|四 sì sseu suh|五 wǔ ou woo|六 liù liou lyoh|七 qī tchi chee|八 bā ba bah|九 jiǔ djiou jyoh|十 shí cheu shr|人 rén jenn ren|口 kǒu ko-ou koh|日 rì jeu rr|月 yuè yué yweh|山 shān chane shan|水 shuǐ chouei shway|火 huǒ houo hwor|木 mù mou moo|土 tǔ tou too|天 tiān tiène tyen|' +
    '大 dà da dah|小 xiǎo siao shyow|上 shàng chang shahng|下 xià sia shyah|中 zhōng djong joong|女 nǚ nu nyoo|子 zǐ dzeu dzuh|手 shǒu cho-ou show|目 mù mou moo|耳 ěr eur ar|马 mǎ ma mah|牛 niú niou nyoh|羊 yáng yang yahng|鱼 yú yu yoo|鸟 niǎo niao nyow|门 mén menn mun|米 mǐ mi mee|云 yún yunn yoon|雨 yǔ yu yoo|田 tián tiène tyen|' +
    '你 nǐ ni nee|好 hǎo hao how|国 guó gouo gwor|朋 péng peung pung|友 yǒu yo-ou yoh|谢 xiè sié shyeh|妈 mā ma mah|爸 bà ba bah|王 wáng ouang wahng|白 bái baï bye|心 xīn sine shin|石 shí cheu shr|竹 zhú djou joo|虫 chóng tchong choong|车 chē tcheu chuh|花 huā houa hwah|我 wǒ ouo wor|爱 ài aï eye|熊 xióng siong shyoong|猫 māo mao mow|' +
    '林 lín line lin|森 sēn senn sun|明 míng ming ming|休 xiū siou shyoh|男 nán nane nan|力 lì li lee|从 cóng tsong tsoong|众 zhòng djong joong|尖 jiān djiène jyen|河 hé heu huh|海 hǎi haï high|湖 hú hou hoo|草 cǎo tsao tsow|打 dǎ da dah|推 tuī touei tway|说 shuō chouo shwor|话 huà houa hwah|她 tā ta tah|吃 chī tcheu chuh|喝 hē heu huh|想 xiǎng siang shyahng|' +
    '百 bǎi baï bye|星 xīng sing shing|期 qī tchi chee|电 diàn diène dyen|脑 nǎo nao now|影 yǐng ying ying|飞 fēi feï fay|机 jī dji jee|冰 bīng bing bing|箱 xiāng siang shyahng|太 tài taï tie|犬 quǎn tchuène chwen|午 wǔ ou woo|入 rù jou roo|本 běn benn bun|末 mò mouo mor|未 wèi oueï way|青 qīng tching ching|清 qīng tching ching|晴 qíng tching ching|请 qǐng tching ching|情 qíng tching ching|' +
    '吗 ma ma mah|方 fāng fang fahng|房 fáng fang fahng|放 fàng fang fahng|蚂 mǎ ma mah|买 mǎi maï my|卖 mài maï my|糖 táng tang tahng|汤 tāng tang tahng|是 shì cheu shr|不 bù bou boo|有 yǒu yo-ou yoh|没 méi meï may|只 zhī djeu jr|张 zhāng djang jahng|条 tiáo tiao tyow|个 gè gueu guh|两 liǎng liang lyahng|书 shū chou shoo|纸 zhǐ djeu jr|' +
    '的 de deu duh|谁 shéi cheï shay|什 shén chenn shun|么 me meu muh|也 yě yé yeh|今 jīn djine jin|在 zài dzaï dzye|家 jiā djia jyah|看 kàn kane kan|茶 chá tcha chah|来 lái laï lie')
    .split('|').forEach(function (l) { var m = l.split(' '); SONS[m[0]] = [m[2], m[3]]; if (!PAR[m[1]]) PAR[m[1]] = m[0]; mets(m[2], m[3]); });

  var HAN = /[\u4e00-\u9fff]/;
  function jetons(t) { return t.match(/[\u4e00-\u9fff]|\{[^}]+\}|[^{\u4e00-\u9fff]+/g) || []; }
  // ce que l'écran montre : {1} à {4} et les caractères sont des dessins, le pinyin un mot en couleur
  function ecrans(fr, en, apres) {
    var vus = [], n = apres || 0;
    var f = jetons(fr).map(function (j) { if (!HAN.test(j) && j[0] !== '{') return j; n++; vus.push([j, n]); return balise(j, n); }).join('');
    var e = jetons(en).map(function (j) { if (!HAN.test(j) && j[0] !== '{') return j; for (var i = 0; i < vus.length; i++) if (vus[i][0] === j) return balise(j, vus.splice(i, 1)[0][1]); throw new Error('jeu-chinois : ' + j + ' en trop dans « ' + en + ' »'); }).join('');
    if (vus.length) throw new Error('jeu-chinois : ' + vus[0][0] + ' perdu dans « ' + en + ' »');
    return [f, e];
  }
  function balise(j, n) { return HAN.test(j) || /^\{[1-4]\}$/.test(j) ? '<' + n + '/>' : '<' + n + '>' + j.slice(1, -1) + '</' + n + '>'; }
  var VOY = { a: 'āáǎà', e: 'ēéěè', i: 'īíǐì', o: 'ōóǒò', u: 'ūúǔù', 'ü': 'ǖǘǚǜ' };
  function sansTon(p) { return Array.from(p).map(function (l) { for (var v in VOY) if (VOY[v].indexOf(l) >= 0) return v; return l; }).join(''); }
  // ce que la voix dit : les mêmes morceaux que « paroles » dans jeu.js. i : 0 en français, 1 en anglais
  function paroles(t, i, zh) {
    var suite = [];
    t.replace(/([\u4e00-\u9fff]+)( \{[^}]+\})?|\{([^}]+)\}|([^{\u4e00-\u9fff]+)/g, function (_, z, x, p, f) {
      if (p) { if (/^[1-4]$/.test(p)) return ''; if (PAR[p]) z = PAR[p]; else { f = sansTon(p); if (i) f = { 'ni hao': 'nee how', 'hai ma': 'high mah', 'hao': 'how' }[f] || f; } }
      if (z) suite.push(zh ? 0 : Array.from(z).map(function (c) { return SONS[c][i]; }).join('-')); else if (/[a-zà-ÿ0-9]/i.test(f)) suite.push(f);
      return '';
    });
    return suite;
  }
  function net(t) { return t.replace(/\s+([,.!?:;…’])/g, '$1').trim(); }
  function voix(t) { return t.replace(/[«»]/g, ' ').replace(/\s+/g, ' ').trim(); }
  var DEBUT = /^(?:[\u4e00-\u9fff]|\{[1-4]\}|\s)+/;
  function P(fr, en) {
    T[fr] = en; if (/[éèàù]/.test(en)) pinyins.push(fr); if (voix(fr) !== fr) fait(voix(fr), en);
    if (!HAN.test(fr) && !/\{/.test(fr)) { avecSens(fr, en); return; }
    var x = ecrans(fr, en); fait(x[0], x[1]);
    var a = DEBUT.exec(fr), b = DEBUT.exec(en);      // les dessins du début ne comptent pas dans la phrase : elle commence après eux
    if (a) { if (!b || a[0].trim() !== b[0].trim()) throw new Error('jeu-chinois : le début change, « ' + en + ' »'); x = ecrans(fr.slice(a[0].length), en.slice(b[0].length)); fait(x[0], x[1]); }
    avecSens(fr, en);
    fait(voix(paroles(fr, 0).join(' ')), net(paroles(en, 1).join(' ')));
    var f = paroles(fr, 0, 1), e = paroles(en, 1, 1); if (f.length === e.length) f.forEach(function (m, i) { if (m && e[i]) fait(voix(m), net(e[i])); });
  }
  // après une erreur : le sens du caractère touché, puis l'aide
  function avecSens(fr, en) {
    var v = voix(paroles(fr, 0).join(' ')), w = net(paroles(en, 1).join(' ')); if (v) fait('{x} viendra après. ' + v, '{x} comes later. ' + w);
    var x = ecrans(fr, en, 1); fait('<1>{=p}</1> : « {x} ». ' + x[0], '<1>{p}</1>: ‘{x}’. ' + x[1]); }
  function tout(o) { Object.keys(o).forEach(function (k) { P(k, o[k]); }); }

  /* ---------- les grandes missions ---------- */
  tout({
    "Le soleil 日 et la lune 月, ensemble.": "The sun 日 and the moon 月, together.",
    "Une personne 人, contre un arbre 木.": "A person 人, against a tree 木.",
    "Un champ 田 et de la force 力.": "A field 田 and some strength 力.",
    "Un arbre 木, et un trait qui montre la racine.": "A tree 木, and a stroke that shows the root.",
    "C’est 买, « acheter », avec 十 au-dessus.": "It is 买, ‘buy’, with 十 on top.",
    "Une main 手 au-dessus d’un œil 目 : on regarde au loin.": "A hand 手 above an eye 目: someone looking far away.",
    "Le soleil 日 pour le sens, 青 pour le son.": "The sun 日 for the meaning, 青 for the sound.",
    "La parole pour le sens, 青 pour le son.": "Speech for the meaning, 青 for the sound.",
    "À gauche, trois gouttes d’eau.": "On the left, three drops of water.",
    "En haut, deux brins d’herbe.": "At the top, two blades of grass.",
    "Le caractère 大, « grand », avec un point en dessous.": "The character 大, ‘big’, with a dot underneath.",
    "Une femme 女 et son enfant 子, côte à côte.": "A woman 女 and her child 子, side by side.",
    "À gauche 女, la femme ; à droite 马, qui donne le son « ma ».": "On the left 女, the woman; on the right 马, which gives the sound ‘ma’.",

    "Voici huit pièces. En les assemblant, on fabrique d’autres caractères : à toi de deviner lesquels !": "Here are eight pieces. Put them together and you make other characters: can you guess which?",
    "Un seul 木 est un arbre. Que veulent dire deux arbres côte à côte ?": "One 木 is a tree. What do two trees side by side mean?",
    "Plusieurs arbres au même endroit : qu’est-ce que ça fait ?": "Several trees in the same place: what does that make?",
    "林 {lín}, c’est un petit bois : plusieurs arbres ensemble.": "林 {lín} is a small wood: several trees together.",
    "Et la forêt la plus épaisse, avec le plus d’arbres : lequel est-ce ?": "And the thickest forest, with the most trees: which one is it?",
    "Compte les arbres dans chaque caractère.": "Count the trees in each character.",
    "Trois arbres : 森 {sēn}, la forêt profonde.": "Three trees: 森 {sēn}, the deep forest.",
    "Le soleil et la lune brillent tous les deux. Fabrique le caractère qui veut dire « clair ».": "The sun and the moon both shine. Make the character that means ‘bright’.",
    "Il faut le soleil et la lune.": "You need the sun and the moon.",
    "日 + 月 = 明 {míng} : clair, lumineux.": "日 + 月 = 明 {míng}: bright, full of light.",
    "À gauche, une personne (toute mince). À droite, un arbre. Que fait-elle, adossée au tronc ?": "On the left, a person (very thin). On the right, a tree. What is this person doing, leaning on the trunk?",
    "Imagine une longue marche, puis un arbre et son ombre…": "Imagine a long walk, then a tree and its shade…",
    "休 {xiū} : se reposer. La personne 人 devient mince quand elle se met à gauche.": "休 {xiū}: to rest. The person 人 gets thin when standing on the left.",
    "Autrefois, on disait « l’homme » avec un champ et de la force. Fabrique ce caractère.": "Long ago, ‘man’ was written with a field and some strength. Make this character.",
    "Cherche le champ, avec ses quatre carrés, et la force.": "Look for the field, with its four squares, and the strength.",
    "田 + 力 = 男 {nán} : l’homme.": "田 + 力 = 男 {nán}: man.",
    "En haut 小, petit. En bas 大, grand. Quelle forme est petite en haut et grande en bas ?": "At the top 小, small. At the bottom 大, big. What shape is small at the top and big at the bottom?",
    "Pense au sommet d’une montagne ou au bout d’un crayon taillé.": "Think of a mountain top, or the tip of a sharpened pencil.",
    "尖 {jiān} : pointu. Petit en haut, grand en bas !": "尖 {jiān}: pointed. Small at the top, big at the bottom!",
    "Une personne marche derrière une autre. Que veut dire ce caractère ?": "One person walks behind another. What does this character mean?",
    "Regarde : deux fois 人, l’un derrière l’autre.": "Look: 人 twice, one behind the other.",
    "从 {cóng} : suivre.": "从 {cóng}: follow.",
    "Deux personnes, c’est « suivre ». Et trois personnes ensemble ?": "Two people is ‘follow’. What about three people together?",
    "C’est la même idée que les trois arbres de la forêt.": "It is the same idea as the three trees of the forest.",
    "众 {zhòng} : la foule. Trois fois la même chose, cela veut souvent dire « beaucoup ».": "众 {zhòng}: a crowd. The same thing three times often means ‘many’.",

    "La partie rouge s’appelle la clé. Elle donne une idée du sens.": "The red part is called the key. It gives you a clue to the meaning.",
    "Regarde la clé rouge. Que peut vouloir dire ce caractère ?": "Look at the red key. What could this character mean?",
    "Trois petites gouttes à gauche : c’est la clé de l’eau.": "Three little drops on the left: that is the water key.",
    "河 {hé} : la rivière. Trois gouttes : il y a de l’eau là-dedans !": "河 {hé}: river. Three drops: there is water in there!",
    "Et celui-ci ? Regarde bien sa clé, tout en haut.": "And this one? Look closely at its key, right at the top.",
    "Deux petits brins qui poussent : la clé des plantes.": "Two little shoots growing: the plant key.",
    "草 {cǎo} : l’herbe. La même clé coiffe 花, la fleur.": "草 {cǎo}: grass. The same key sits on top of 花, flower.",
    "Cette clé est une main, 手, toute serrée. Que veut dire le caractère ?": "This key is a hand, 手, squeezed thin. What does the character mean?",
    "Qu’est-ce qu’on fait avec la main ?": "What do you do with your hand?",
    "打 {dǎ} : frapper. La clé de la main se trouve aussi dans 推, pousser.": "打 {dǎ}: hit. The hand key is also in 推, push.",
    "Lequel veut dire « lac » ? Tu ne l’as jamais vu : aide-toi des clés.": "Which one means ‘lake’? You have never seen it: let the keys help you.",
    "Un lac, c’est plein d’eau. Cherche les trois gouttes.": "A lake is full of water. Look for the three drops.",
    "湖 {hú} : le lac.": "湖 {hú}: lake.",
    "Lequel veut dire « manger » ?": "Which one means ‘eat’?",
    "On mange avec la bouche 口.": "You eat with your mouth 口.",
    "吃 {chī} : manger, avec la petite bouche 口 à gauche.": "吃 {chī}: eat, with the little mouth 口 on the left.",
    "Lequel veut dire « parler » ?": "Which one means ‘speak’?",
    "Cherche la clé de la parole : un point, puis un coin.": "Look for the speech key: a dot, then a corner.",
    "说 {shuō} : parler. Même clé que 话, la parole.": "说 {shuō}: speak. The same key as 话, speech.",
    "Un seul de ces caractères n’a pas la clé de l’eau. Lequel ?": "Only one of these characters does not have the water key. Which one?",
    "Cherche celui qui n’a pas les trois gouttes à gauche.": "Look for the one without three drops on the left.",
    "话 {huà} a la clé de la parole. Les trois autres sont pleins d’eau.": "话 {huà} has the speech key. The other three are full of water.",
    "« Elle » se dit {tā}. Quel caractère l’écrit ?": "‘She’ is {tā}. Which character writes it?",
    "Cherche la clé de la femme 女.": "Look for the woman key 女.",
    "她 {tā} : elle, avec 女 à gauche.": "她 {tā}: she, with 女 on the left.",
    "La clé est en bas : c’est 心, le cœur. Que veut dire ce caractère ?": "The key is at the bottom: it is 心, the heart. What does this character mean?",
    "En Chine, on disait que les idées venaient du cœur.": "In China, people used to say that ideas came from the heart.",
    "想 {xiǎng} : penser. Pour les anciens Chinois, on pensait avec le cœur !": "想 {xiǎng}: think. In ancient China, people said you think with your heart!",

    "Pour dire vingt-trois, le chinois dit : deux, dix, trois. Et avec les nombres, on fait aussi les mois et les jours !": "To say twenty-three, Chinese says: two, ten, three. And numbers also make the months and the days!",
    "Combien font 十五 plus 七 ?": "How much is 十五 plus 七?",
    "十五, c’est quinze ; 七, c’est sept.": "十五 is fifteen; 七 is seven.",
    "Quinze plus sept, vingt-deux : 二十二, « deux-dix-deux ».": "Fifteen plus seven is twenty-two: 二十二, ‘two-ten-two’.",
    "Combien font 七十 moins 七 ?": "How much is 七十 minus 七?",
    "七十, c’est soixante-dix ; 七, c’est sept.": "七十 is seventy; 七 is seven.",
    "Soixante-dix moins sept, soixante-trois : 六十三.": "Seventy minus seven is sixty-three: 六十三.",
    "月 veut dire lune… et aussi mois. Les mois sont numérotés ! Quel mois est-ce ?": "月 means moon… and month too. The months have numbers! Which month is this?",
    "五, c’est cinq. Compte les mois : janvier, un ; février, deux…": "五 is five. Count the months: January, one; February, two…",
    "五月 {wǔyuè} : le mois cinq, mai.": "五月 {wǔyuè}: month five, May.",
    "Écris « décembre », le douzième mois.": "Write ‘December’, the twelfth month.",
    "Le nombre douze d’abord (dix, deux), puis le mois.": "First the number twelve (ten, two), then the month.",
    "十二月 {shí’èryuè} : le mois douze.": "十二月 {shí’èryuè}: month twelve.",
    "星期一, c’est lundi. Alors, quel jour est-ce ?": "星期一 is Monday. So which day is this?",
    "Lundi porte le numéro un. Compte jusqu’à 四, quatre.": "Monday is number one. Count up to 四, four.",
    "星期四 {xīngqīsì} : le jour quatre de la semaine, jeudi.": "星期四 {xīngqīsì}: day four of the week, Thursday.",
    "Aujourd’hui, c’est 星期三. Quel jour sera-t-on dans deux jours ?": "Today is 星期三. What day will it be in two days?",
    "三, c’est trois. Dans deux jours, ajoute deux.": "三 is three. In two days: add two.",
    "Trois plus deux, cinq : 星期五, vendredi.": "Three plus two is five: 星期五, Friday.",
    "Quel nombre est-ce ?": "What number is this?",
    "Le chiffre d’avant 百 dit les centaines, celui d’avant 十 les dizaines.": "The digit before 百 tells the hundreds, the one before 十 the tens.",
    "Le chiffre d’avant 十 dit combien il y a de dizaines.": "The digit before 十 tells how many tens there are.",

    "En chinois, deux caractères se tiennent la main pour faire un nouveau mot. Retiens ces huit-là, puis devine !": "In Chinese, two characters hold hands to make a new word. Remember these eight, then guess!",
    "Électricité + cerveau. Qu’est-ce que c’est ?": "Electricity + brain. What is it?",
    "Une machine électrique qui calcule et qui se souvient, comme un cerveau.": "An electric machine that counts and remembers, like a brain.",
    "电脑 {diànnǎo} : l’ordinateur, un cerveau électrique.": "电脑 {diànnǎo}: computer, an electric brain.",
    "Électricité + parole. Qu’est-ce que c’est ?": "Electricity + speech. What is it?",
    "Grâce à l’électricité, la parole va très loin…": "With electricity, speech travels very far…",
    "电话 {diànhuà} : le téléphone.": "电话 {diànhuà}: telephone.",
    "Électricité + ombre. Des ombres qui bougent sur un écran… Qu’est-ce que c’est ?": "Electricity + shadow. Shadows moving on a screen… What is it?",
    "On s’assoit dans une grande salle noire pour en voir un.": "You sit in a big dark room to watch one.",
    "电影 {diànyǐng} : le film, des ombres électriques.": "电影 {diànyǐng}: film, electric shadows.",
    "Fabrique le mot « avion » : une machine qui vole.": "Make the word ‘plane’: a machine that flies.",
    "D’abord ce qu’elle fait, voler. Ensuite ce que c’est, une machine.": "First what it does: fly. Then what it is: a machine.",
    "飞机 {fēijī} : l’avion.": "飞机 {fēijī}: plane.",
    "Fabrique le mot « réfrigérateur » : une boîte de glace.": "Make the word ‘fridge’: an ice box.",
    "La glace d’abord, la boîte à la fin.": "Ice first, box at the end.",
    "冰箱 {bīngxiāng} : le réfrigérateur. Le mot principal vient toujours à la fin : c’est une boîte.": "冰箱 {bīngxiāng}: fridge. The main word always comes last: it is a box.",
    "Main + machine. Qu’est-ce que c’est ?": "Hand + machine. What is it?",
    "Une machine que beaucoup de gens gardent dans la main.": "A machine that many people keep in their hand.",
    "手机 {shǒujī} : le téléphone portable.": "手机 {shǒujī}: mobile phone.",
    "Le « cheval de rivière » : quel animal est-ce ?": "The ‘river horse’: which animal is it?",
    "Il est énorme et passe ses journées dans la rivière. En grec aussi, son nom veut dire « cheval de fleuve ».": "It is huge and spends its days in the river. In Greek, too, its name means ‘river horse’.",
    "河马 {hémǎ} : l’hippopotame. En grec, hippos est le cheval, et potamos le fleuve : la même idée !": "河马 {hémǎ}: hippopotamus. In Greek, hippos is horse and potamos is river: the same idea!",
    "Alors, quel mot veut dire « hippocampe », le petit cheval de la mer ?": "So which word means ‘seahorse’?",
    "Cherche la mer, 海, avec le cheval, 马.": "Look for the sea, 海, with the horse, 马.",
    "海马 {hǎimǎ} : l’hippocampe.": "海马 {hǎimǎ}: seahorse. Just like in English!",
    "Fabrique le mot « tramway » : une voiture électrique… sur des rails.": "Make the word ‘tram’: an electric car… on rails.",
    "L’électricité d’abord, la voiture à la fin.": "Electricity first, car at the end.",
    "电车 {diànchē} : le tramway. Avec 火 devant, ce serait 火车, le train.": "电车 {diànchē}: tram. With 火 in front, it would be 火车, train.",

    "Un point, un trait un peu plus long, et tout change ! Regarde bien ces caractères.": "One dot, one stroke a little longer, and everything changes! Look closely at these characters.",
    "Lequel veut dire « chien » ?": "Which one means ‘dog’?",
    "Pour le chien, le point est en haut, à droite.": "For the dog, the dot is at the top, on the right.",
    "犬 {quǎn} : le chien. Avec le point en bas, c’est 太 {tài}, « trop ».": "犬 {quǎn}: dog. With the dot at the bottom, it is 太 {tài}, ‘too much’.",
    "Lequel veut dire « midi » ?": "Which one means ‘midday’?",
    "Le trait debout de la vache dépasse en haut. Celui de midi, non.": "The cow’s standing stroke sticks out at the top. The one in ‘midday’ does not.",
    "午 {wǔ} : midi. Si le trait dépasse en haut, c’est 牛, la vache.": "午 {wǔ}: midday. If the stroke sticks out at the top, it is 牛, the cow.",
    "Ajoute un seul trait à 日. Lequel peux-tu obtenir ?": "Add just one stroke to 日. Which one can you get?",
    "日 a quatre traits. Celui que tu cherches en a donc cinq.": "日 has four strokes. So the one you want has five.",
    "白 {bái}, « blanc » : c’est 日 avec un petit trait sur la tête.": "白 {bái}, ‘white’: it is 日 with a little stroke on its head.",
    "Ajoute un trait sur la tête de 白. Tu obtiens…": "Add a stroke on the head of 白. You get…",
    "C’est aussi un nombre : dix fois dix.": "It is a number too: ten times ten.",
    "百 {bǎi} : cent.": "百 {bǎi}: a hundred.",
    "Ajoute un petit trait en bas de l’arbre 木, pour montrer sa racine. Lequel est-ce ?": "Add a little stroke at the foot of the tree 木, to show its root. Which one is it?",
    "Le petit trait est tout en bas du tronc.": "The little stroke is right at the bottom of the trunk.",
    "本 {běn} : la racine. Il sert aussi à compter les livres !": "本 {běn}: root. It is also used to count books!",
    "« La fin » : c’est le bout de l’arbre, le trait du haut est le plus long. Lequel est-ce ?": "‘The end’: it is the tip of the tree, and the top stroke is the longest. Which one is it?",
    "Compare les deux traits couchés : celui du haut doit être le plus long.": "Compare the two lying strokes: the top one must be the longest.",
    "末 {mò} : la fin. Dans 未 {wèi}, « pas encore », c’est le trait du bas le plus long.": "末 {mò}: the end. In 未 {wèi}, ‘not yet’, the bottom stroke is the longest.",
    "Lequel veut dire « entrer » ?": "Which one means ‘enter’?",
    "Dans « entrer », le trait de droite passe au-dessus de celui de gauche.": "In ‘enter’, the right stroke goes above the left one.",
    "入 {rù} : entrer. Dans 人, la personne, c’est le trait de gauche qui monte le plus haut.": "入 {rù}: enter. In 人, person, the left stroke goes up higher.",
    "Enlève le trait debout du roi 王. Que reste-t-il ?": "Take away the standing stroke of the king 王. What is left?",
    "Regarde les traits couchés du roi, et compte-les.": "Look at the king’s lying strokes, and count them.",
    "Il reste 三, trois traits couchés !": "What is left is 三, three lying strokes!",

    "Beaucoup de caractères ont deux morceaux : la clé donne le sens, l’autre donne le son. Voici trois morceaux qui donnent leur son.": "Many characters have two parts: the key gives the meaning, the other gives the sound. Here are three parts that give their sound.",
    "La clé de l’eau, et 青 pour le son. Comment est l’eau ?": "The water key, and 青 for the sound. What is the water like?",
    "C’est une eau si propre qu’on voit le fond.": "The water is so clean that you can see the bottom.",
    "清 {qīng} : limpide. 青 lui donne son son, qing.": "清 {qīng}: clear. 青 gives it its sound, qing.",
    "Ils se disent tous « qing ». Lequel veut dire « il fait beau, le ciel est dégagé » ?": "They all sound like ‘qing’. Which one means ‘fine weather, clear sky’?",
    "Quand il fait beau, on voit… 日 !": "When the weather is fine, you can see… 日!",
    "晴 {qíng} : le ciel est dégagé. La clé est le soleil 日.": "晴 {qíng}: the sky is clear. The key is the sun 日.",
    "Et lequel veut dire « s’il te plaît » ?": "And which one means ‘please’?",
    "C’est quelque chose que l’on dit : cherche la clé de la parole.": "It is something you say: look for the speech key.",
    "请 {qǐng} : s’il te plaît. La clé est la parole.": "请 {qǐng}: please. The key is speech.",
    "Et lequel veut dire « sentiment » ?": "And which one means ‘feeling’?",
    "Les sentiments viennent du cœur. À gauche, le cœur 心 se tient debout : un trait et deux petits points.": "Feelings come from the heart. On the left, the heart 心 stands up straight: one stroke and two little dots.",
    "情 {qíng} : le sentiment. La clé est le cœur, debout.": "情 {qíng}: feeling. The key is the heart, standing up.",
    "Regarde le morceau de droite. Comment peut se dire ce caractère ?": "Look at the part on the right. How might you say this character?",
    "En bas, on reconnaît 方 {fāng}.": "At the bottom, you can spot 方 {fāng}.",
    "房 {fáng} : le logement. 方 donne le son ; seul le ton change.": "房 {fáng}: a place to live. 方 gives the sound; only the tone changes.",
    "放 se dit {fàng}. Quel morceau donne le son ?": "放 is said {fàng}. Which part gives the sound?",
    "Cherche le morceau de gauche.": "Look for the part on the left.",
    "方 {fāng} donne le son de 放 {fàng}, « poser ».": "方 {fāng} gives its sound to 放 {fàng}, ‘put down’.",
    "La clé est un insecte, 虫. 马 donne seulement le son. Quel animal est-ce ?": "The key is an insect, 虫. 马 only gives the sound. Which animal is it?",
    "C’est un tout petit animal : la clé dit le sens. Le cheval ne prête que sa voix.": "It is a tiny animal: the key tells the meaning. The horse only lends its voice.",
    "蚂 {mǎ} sert à écrire « fourmi ». 马 n’est là que pour le son.": "蚂 {mǎ} is used to write ‘ant’. 马 is only there for the sound.",
    "妈 {mā}, maman. 蚂 {mǎ}, fourmi. 吗 {ma}, le mot des questions. Quel morceau se cache dans les trois ?": "妈 {mā}, mum. 蚂 {mǎ}, ant. 吗 {ma}, the question word. Which part is hiding in all three?",
    "Regarde à droite de chacun.": "Look at the right side of each one.",
    "马 {mǎ}, le cheval : il donne le son « ma » aux trois.": "马 {mǎ}, the horse: it gives the sound ‘ma’ to all three.",

    "Même son, autre musique, autre sens ! Acheter et vendre, soupe et bonbon : écoute la différence.": "Same sound, different tune, different meaning! Buy and sell, soup and sweet: hear the difference.",
    "Tu veux un bonbon, pas une soupe. Sur « tang », ta voix…": "You want a sweet, not a soup. On ‘tang’, your voice…",
    "Le bonbon, c’est {táng}. Regarde dans quel sens va l’accent.": "The sweet is {táng}. Look which way the accent goes.",
    "糖 {táng} monte : le bonbon. 汤 {tāng} reste plat : la soupe.": "糖 {táng} goes up: the sweet. 汤 {tāng} stays flat: the soup.",
    "La marchande dit : « Je vends ! » Comment prononce-t-elle « mai » ?": "The shopkeeper says: ‘I sell!’ How does she say ‘mai’?",
    "L’autre veut dire « acheter » : il descend, puis remonte.": "The other one means ‘buy’: it goes down, then up again.",
    "卖 {mài} : vendre, la voix tombe. 买 {mǎi} : acheter, la voix se creuse.": "卖 {mài}: sell, the voice falls. 买 {mǎi}: buy, the voice dips.",
    "L’accent se pose sur une seule voyelle : d’abord sur a ou e, s’il y en a. Lequel est bien écrit ?": "The accent goes on one vowel only: on a or e first, if there is one. Which one is written correctly?",
    "Il y a un a dans « hao ».": "There is an a in ‘hao’.",
    "{hǎo} : c’est toujours le a qui porte l’accent.": "{hǎo}: the a always carries the accent.",
    "Sans a, sans e, et sans « ou », c’est la dernière voyelle qui porte l’accent. Lequel est bien écrit ?": "With no a, no e and no ‘ou’, the last vowel carries the accent. Which one is written correctly?",
    "Quelle est la dernière voyelle de « liu » ?": "What is the last vowel in ‘liu’?",
    "{liù}, six : l’accent est sur le u, la dernière voyelle.": "{liù}, six: the accent is on the u, the last vowel.",
    "Quand deux tons creux se suivent, le premier se met à monter. Comment entend-on 你好 {nǐ hǎo} ?": "When two dipping tones come together, the first one starts to rise. What do you hear for 你好 {nǐ hǎo}?",
    "Le premier doit monter, comme quand on demande « quoi ? ».": "The first one must rise, as when you ask ‘what?’.",
    "On écrit {nǐ hǎo}, mais on entend {ní hǎo}.": "We write {nǐ hǎo}, but we hear {ní hǎo}.",
    "Dans lequel de ces mots y a-t-il deux tons creux de suite ?": "Which of these words has two dipping tones in a row?",
    "Le ton creux est un petit accent en forme de vallée : il en faut deux.": "The dipping tone is a little accent shaped like a valley: you need two.",
    "海马 : deux creux. Le premier monte donc quand on le dit : {hái mǎ}.": "海马: two dips. So the first one rises when you say it: {hái mǎ}.",
    "Quelle est la musique de 中国 {Zhōngguó}, la Chine ?": "What is the tune of 中国 {Zhōngguó}, China?",
    "Lis les deux accents, l’un après l’autre.": "Read the two accents, one after the other.",
    "中国 {Zhōngguó} : la voix reste plate, puis monte.": "中国 {Zhōngguó}: the voice stays flat, then rises.",

    "Une phrase chinoise, c’est simple : qui, puis fait quoi, puis quoi. Et les verbes ne changent jamais !": "A Chinese sentence is simple: who, then does what, then to what. And verbs never change!",
    "Écris : « J’aime maman. »": "Write: “I love Mum.”",
    "Comme en français : moi, aimer, maman.": "Just like in English: I, love, Mum.",
    "Qui, puis le verbe, puis quoi.": "Who, then the verb, then what.",
    "Qui mange qui ?": "Who eats whom?",
    "Celui qui mange est avant le verbe 吃.": "The one that eats comes before the verb 吃.",
    "L’ordre dit tout : change l’ordre, et c’est le poisson qui mange !": "The order says it all: change the order, and the fish does the eating!",
    "Écris : « Le poisson ne mange pas le chat. »": "Write: “The fish does not eat the cat.”",
    "Celui qui agit d’abord. Puis 不, juste avant le verbe.": "First the one that acts. Then 不, just before the verb.",
    "不 {bù} se met juste avant le verbe pour dire « ne… pas ».": "不 {bù} goes just before the verb to say ‘not’.",
    "Écris la question : « Tu bois de l’eau ? »": "Write the question: “Do you drink water?”",
    "La phrase ne change pas : toi, boire, eau. Et 吗 vient tout à la fin.": "The sentence does not change: you, drink, water. And 吗 comes right at the end.",
    "Ajoute 吗 {ma} à la fin, et ta phrase devient une question.": "Add 吗 {ma} at the end, and your sentence becomes a question.",
    "Que dit cette phrase ?": "What does this sentence say?",
    "As-tu vu 不, juste avant le verbe ?": "Did you see 不, just before the verb?",
    "不 + 是 : « ne pas être ».": "不 + 是: ‘not be’.",
    "Avec « avoir », 不 est interdit : on dit 没. Comment dit-on « Je n’ai pas de chat » ?": "With ‘have’, 不 is not allowed: you say 没. How do you say “I do not have a cat”?",
    "Il faut 没 juste avant 有.": "You need 没 just before 有.",
    "没有 {méiyǒu} : ne pas avoir. C’est le seul verbe qui refuse 不 !": "没有 {méiyǒu}: not have. It is the only verb that refuses 不!",
    "Que demande-t-on ?": "What is the question?",
    "有, c’est avoir. 吗 pose une question.": "有 is have. 吗 asks a question.",
    "你有马吗 : « toi avoir cheval, est-ce que ? »": "你有马吗: ‘you have horse, yes or no?’",
    "Écris : « Je ne bois pas de soupe. »": "Write: “I do not drink soup.”",
    "不 va juste avant le verbe. Et la soupe, ici, on la boit !": "不 goes just before the verb. And here, soup is something you drink!",
    "不 devant tous les verbes, 没 devant 有.": "不 before all verbs, 没 before 有.",

    "En français, on dit « une feuille de papier ». En chinois, il faut toujours un petit mot de ce genre entre le nombre et la chose.": "In English, we say ‘a sheet of paper’. In Chinese, you always need a little word like ‘sheet’ between the number and the thing.",
    "Trois livres : quel mot manque ?": "Three books: which word is missing?",
    "Quel mot compte les livres ?": "Which word counts books?",
    "三本书 {sān běn shū} : trois livres.": "三本书 {sān běn shū}: three books.",
    "Une feuille de papier : quel mot manque ?": "A sheet of paper: which word is missing?",
    "Une feuille, c’est tout plat.": "A sheet is completely flat.",
    "一张纸 : une feuille de papier.": "一张纸: a sheet of paper.",
    "Une rivière : quel mot manque ?": "A river: which word is missing?",
    "Une rivière, c’est long et souple, comme un ruban.": "A river is long and bendy, like a ribbon.",
    "一条河 : une rivière. On compte aussi les poissons avec 条.": "一条河: a river. Fish are also counted with 条.",
    "Un ami : quel mot manque ?": "A friend: which word is missing?",
    "Un ami, c’est une personne.": "A friend is a person.",
    "一个朋友 : un ami. 个 sert pour les gens et pour beaucoup d’autres choses.": "一个朋友: a friend. 个 is used for people and for many other things.",
    "Devant un mot compteur, « deux » ne se dit pas 二 mais 两. Lequel veut dire « deux chats » ?": "Before a counting word, ‘two’ is not 二 but 两. Which one means ‘two cats’?",
    "Il faut 两, puis le mot qui compte les animaux.": "You need 两, then the word that counts animals.",
    "两只猫 {liǎng zhī māo} : deux chats.": "两只猫 {liǎng zhī māo}: two cats.",
    "Écris : « cinq oiseaux ».": "Write: ‘five birds’.",
    "Le nombre, le mot compteur des animaux, puis l’oiseau.": "The number, the counting word for animals, then the bird.",
    "Nombre + mot compteur + chose.": "Number + counting word + thing.",
    "Un seul ne se compte pas avec 条. Lequel ?": "Only one is not counted with 条. Which one?",
    "条 compte ce qui est long et souple.": "条 counts things that are long and bendy.",
    "书, le livre, se compte avec 本.": "书, book, is counted with 本.",
    "Écris : « J’ai deux livres. »": "Write: “I have two books.”",
    "Moi, avoir, deux (celui qui compte), le mot des livres, livre.": "I, have, two (the counting one), the word for books, book.",
    "我有两本书 : le mot compteur est obligatoire, même dans une phrase.": "我有两本书: you must use the counting word, even in a sentence.",

    "En chinois, le mot de question prend tout simplement la place de la réponse. Regarde ces petits mots.": "In Chinese, the question word simply takes the place of the answer. Look at these little words.",
    "Écris « mon chat » : le chat de moi, à l’envers du français.": "Write ‘my cat’: in Chinese, it is ‘me’s cat’.",
    "Celui à qui c’est, puis 的, puis la chose.": "First the owner, then 的, then the thing.",
    "我的猫 {wǒ de māo} : 的 relie le propriétaire à la chose.": "我的猫 {wǒ de māo}: 的 links the owner to the thing, like ’s in English.",
    "Qu’est-ce que c’est ?": "What is this?",
    "Le propriétaire vient d’abord ; la chose vient à la fin.": "The owner comes first; the thing comes last.",
    "En chinois, la chose dont on parle est à la fin : 书, le livre.": "In Chinese, the thing we are talking about comes last: 书, the book.",
    "Écris : « Qui mange le poisson ? »": "Write: “Who eats the fish?”",
    "Mets 谁 à la place de celui qui mange. Pas besoin de 吗.": "Put 谁 in the place of the one that eats. No need for 吗.",
    "谁 {shéi} prend la place de la personne. Avec 谁, on n’ajoute pas 吗.": "谁 {shéi} takes the place of the person. With 谁, you do not add 吗.",
    "Écris : « Tu manges quoi ? »": "Write: “What do you eat?”",
    "La réponse serait « je mange du riz » : 什么 prend la place du riz.": "The answer would be ‘I eat rice’: 什么 takes the place of the rice.",
    "你吃什么 : le mot de question reste à la place de la réponse.": "你吃什么: the question word stays where the answer goes.",
    "On te demande ceci. Quelle est la bonne réponse ?": "Someone asks you this. Which is the right answer?",
    "La question parle de 喝, boire.": "The question is about 喝, drink.",
    "On remplace 什么 par la réponse : 水.": "You swap 什么 for the answer: 水.",
    "Écris : « Moi aussi, j’aime maman. »": "Write: “I love Mum too.”",
    "也, « aussi », se glisse juste avant le verbe.": "也, ‘too’, slips in just before the verb.",
    "也 {yě} se met avant le verbe, comme 不.": "也 {yě} goes before the verb, like 不.",
    "À qui est le livre ? Lis bien.": "Whose book is it? Read carefully.",
    "Regarde ce que 不 vient nier : « ce n’est pas… »": "Look at what 不 says no to: ‘it is not…’",
    "« Ton livre, pas mon livre » : il est à toi.": "‘Your book, not my book’: it is yours.",
    "谁 + 的 : « de qui ».": "谁 + 的: ‘who’s’.",
    "谁的 : « de qui », donc « à qui ».": "谁的: ‘who’ + ‘’s’, so ‘whose’.",

    "Voici les mots d’une petite histoire. Regarde-les bien : tu vas la lire tout seul, phrase après phrase !": "Here are the words of a little story. Look at them carefully: you are going to read it on your own, one sentence at a time!",
    "L’histoire commence. Quel temps fait-il ?": "The story begins. What is the weather like?",
    "雨 : des gouttes sous un nuage.": "雨: drops under a cloud.",
    "今天下雨 : aujourd’hui, il pleut.": "今天下雨: today it is raining.",
    "Où est le petit chat ?": "Where is the little cat?",
    "在 dit où l’on est ; 家 est l’endroit.": "在 tells where someone is; 家 is the place.",
    "小猫在家 : le petit chat est à la maison.": "小猫在家: the little cat is at home.",
    "Que fait-il ?": "What is it doing?",
    "看, regarder, avec 书, le livre.": "看, look, with 书, book.",
    "看书 : « regarder un livre », c’est lire.": "看书: ‘look at a book’ means read.",
    "Qui arrive ?": "Who is coming?",
    "熊猫 : « ours-chat ». Qui est-ce ?": "熊猫: ‘bear-cat’. Who is it?",
    "熊猫来小猫的家 : le panda vient à la maison du petit chat.": "熊猫来小猫的家: the panda comes to the little cat’s house.",
    "Le panda parle. Que veut-il ?": "The panda speaks. What does it want?",
    "Cherche le mot juste après 有, avoir.": "Look for the word right after 有, have.",
    "« As-tu du thé ? »": "“Do you have any tea?”",
    "Le chat répond. A-t-il du thé ?": "The cat answers. Does it have any tea?",
    "没有 : ne pas avoir. Et ensuite, 我有…": "没有: not have. And then, 我有…",
    "« Je n’ai pas de thé, j’ai de l’eau. »": "“I do not have any tea, I have water.”",
    "Alors, que va boire le panda chez le petit chat ? Réfléchis bien.": "So what will the panda drink at the little cat’s house? Think hard.",
    "Relis dans ta tête : le chat n’a pas de thé. Qu’est-ce qu’il a ?": "Read it again in your head: the cat has no tea. What does it have?",
    "De l’eau, 水 ! Tu as lu toute une histoire en chinois.": "Water, 水! You have read a whole story in Chinese.",
    "Raconte : « Le panda boit de l’eau. »": "Tell the story: “The panda drinks water.”",
    "熊猫喝水. Fin de l’histoire !": "熊猫喝水. The end!"
  });

  /* ---------- les réponses, les mots, les étapes ---------- */
  var M = {
    "un petit bois": "a small wood", "une chaise": "a chair", "une feuille": "a leaf", "elle se repose": "resting", "elle nage": "swimming", "elle écrit": "writing",
    "rond": "round", "plat": "flat", "dormir": "sleep", "tomber": "fall", "la foule": "a crowd", "le roi": "the king", "la montagne": "the mountain", "la maison": "the house", "neiger": "snow", "courir": "run", "laver": "wash",
    "mai": "May", "mars": "March", "août": "August", "jeudi": "Thursday", "mardi": "Tuesday", "samedi": "Saturday",
    "l’orage": "a thunderstorm", "la lampe": "a lamp", "l’école": "school", "le secret": "a secret", "la nuit": "the night", "le parasol": "a parasol", "le gant": "a glove", "le crocodile": "the crocodile",
    "brûlante": "boiling hot", "salée": "salty",
    "monte": "goes up", "reste plate": "stays flat", "tombe": "falls", "plat, puis montant": "flat, then rising", "montant, puis plat": "rising, then flat", "deux fois tombant": "falling twice",
    "Le chat mange le poisson.": "The cat eats the fish.", "Le poisson mange le chat.": "The fish eats the cat.", "Le chat voit le poisson.": "The cat sees the fish.",
    "Je ne suis pas le roi.": "I am not the king.", "Je suis le roi.": "I am the king.", "Es-tu le roi ?": "Are you the king?",
    "As-tu un cheval ?": "Do you have a horse?", "Es-tu un cheval ?": "Are you a horse?", "Tu n’as pas de cheval.": "You do not have a horse.",
    "le livre de maman": "Mum’s book", "la maman du livre": "the book’s mum", "maman lit": "Mum is reading", "à toi": "yours", "à moi": "mine", "à maman": "Mum’s",
    "À qui est le chat ?": "Whose cat is it?", "Où est le chat ?": "Where is the cat?", "Qui aime le chat ?": "Who loves the cat?",
    "Il pleut.": "It is raining.", "Il fait beau.": "It is sunny.", "Il neige.": "It is snowing.", "à la maison": "at home", "dans la rivière": "in the river", "sur la montagne": "on the mountain",
    "Il lit un livre.": "It is reading a book.", "Il boit du thé.": "It is drinking tea.", "Il dort.": "It is asleep.", "un autre chat": "another cat", "du thé": "some tea", "un livre": "a book", "du riz": "some rice",
    "Non, il a de l’eau.": "No, it has water.", "Oui, il a du thé.": "Yes, it has tea.", "Non, il n’a rien.": "No, it has nothing.",

    "l’eau": "water", "l’herbe": "grass", "la main": "the hand", "la parole": "speech", "la bouche": "the mouth", "la femme": "the woman",
    "la famille « qing »": "the ‘qing’ family", "la famille « fang »": "the ‘fang’ family", "la famille « ma »": "the ‘ma’ family", 
    "beaucoup d’animaux": "lots of animals", "les livres": "books", "ce qui est plat": "flat things", "ce qui est long et souple": "long, bendy things", "les gens": "people", "« deux », pour compter": "‘two’, for counting", "deux , pour compter": "two, for counting",

    "un": "one", "deux": "two", "trois": "three", "quatre": "four", "cinq": "five", "six": "six", "sept": "seven", "huit": "eight", "neuf": "nine", "dix": "ten",
    "le un": "one", "le deux": "two", "le trois": "three", "le quatre": "four", "le cinq": "five", "le six": "six", "le sept": "seven", "le huit": "eight", "le neuf": "nine", "le dix": "ten",
    "personne": "person", "la personne": "the person", "bouche": "mouth", "soleil": "sun", "le soleil": "the sun", "lune": "moon", "la lune": "the moon", "montagne": "mountain", "eau": "water", "feu": "fire", "le feu": "fire", "arbre": "tree", "l’arbre": "the tree", "terre": "earth", "la terre": "earth", "ciel": "sky", "le ciel": "the sky",
    "grand": "big", "petit": "small", "dessus": "above", "dessous": "below", "milieu": "middle", "le milieu": "the middle", "femme": "woman", "enfant": "child", "l’enfant": "the child", "main": "hand", "œil": "eye", "l’œil": "the eye", "oreille": "ear", "l’oreille": "the ear",
    "cheval": "horse", "le cheval": "the horse", "vache": "cow", "la vache": "the cow", "mouton": "sheep", "le mouton": "the sheep", "poisson": "fish", "le poisson": "the fish", "oiseau": "bird", "l’oiseau": "the bird", "porte": "door", "la porte": "the door", "riz": "rice", "le riz": "rice", "nuage": "cloud", "le nuage": "the cloud", "pluie": "rain", "la pluie": "rain", "champ": "field", "le champ": "the field",
    "toi": "you", "bon, bien": "good", "bien": "good", "pays": "country", "le pays": "the country", "ami": "friend", "l’ami": "the friend", "remercier": "thank", "merci": "thank you", "maman": "mum", "papa": "dad",
    "roi": "king", "blanc": "white", "cœur": "heart", "le cœur": "the heart", "pierre": "stone", "la pierre": "the stone", "bambou": "bamboo", "le bambou": "bamboo", "insecte": "insect", "l’insecte": "the insect", "voiture": "car", "la voiture": "the car", "fleur": "flower", "la fleur": "the flower", "moi, je": "me, I", "moi": "me", "aimer": "love", "ours": "bear", "l’ours": "the bear", "chat": "cat", "le chat": "the cat",
    "bois": "wood", "le petit bois": "the small wood", "forêt": "forest", "la forêt": "the forest", "clair": "bright", "se reposer": "rest", "homme": "man", "l’homme": "the man", "force": "strength", "la force": "strength", "suivre": "follow", "foule": "crowd", "pointu": "pointed",
    "rivière": "river", "la rivière": "the river", "mer": "sea", "la mer": "the sea", "lac": "lake", "le lac": "the lake", "herbe": "grass", "frapper": "hit", "pousser": "push", "parler": "speak", "parole": "speech", "elle": "she", "manger": "eat", "boire": "drink", "penser": "think",
    "cent": "hundred", "le cent": "a hundred", "étoile": "star", "l’étoile": "the star", "période": "period", "la période": "the period", "électricité": "electricity", "l’électricité": "electricity", "cerveau": "brain", "le cerveau": "the brain", "ombre": "shadow", "l’ombre": "the shadow", "voler": "fly", "machine": "machine", "la machine": "the machine", "glace": "ice", "la glace": "ice", "boîte": "box", "la boîte": "the box",
    "trop": "too much", "chien": "dog", "le chien": "the dog", "midi": "midday", "entrer": "enter", "racine": "root", "la racine": "the root", "fin": "end", "la fin": "the end", "pas encore": "not yet", "« pas encore »": "‘not yet’", "vert ou bleu": "green or blue", "le vert-bleu": "blue-green", "limpide": "clear", "ciel dégagé": "clear sky", "le ciel dégagé": "the clear sky", "s’il te plaît": "please", "« s’il te plaît »": "‘please’", "sentiment": "feeling", "le sentiment": "the feeling",
    "est-ce que ?": "yes or no?", "le mot qui pose la question": "the word that asks the question", "carré": "square", "le carré": "the square", "logement": "place to live", "le logement": "the place to live", "poser": "put down", "fourmi": "ant", "la fourmi": "the ant", "acheter": "buy", "vendre": "sell", "bonbon": "sweet", "le bonbon": "the sweet", "soupe": "soup", "la soupe": "soup",
    "être": "be", "ne… pas": "not", "avoir": "have", "pas, sans": "not, without", "le « pas » qui va avec « avoir »": "the ‘not’ that goes with ‘have’", "pour les animaux": "for animals", "le mot qui compte les animaux": "the word that counts animals", "pour ce qui est plat": "for flat things", "le mot qui compte ce qui est plat": "the word that counts flat things", "pour ce qui est long": "for long things", "le mot qui compte ce qui est long": "the word that counts long things", "pour les gens": "for people", "le mot qui compte les gens": "the word that counts people",
    "deux (pour compter)": "two (for counting)", "le « deux » qui compte": "the ‘two’ for counting", "livre": "book", "le livre": "the book", "papier": "paper", "le papier": "paper", "de (à qui ?)": "’s (whose?)", "le petit mot « de »": "the little word ‘’s’", "qui": "who", "quoi (début)": "what (start)", "le début du mot « quoi »": "the start of the word ‘what’", "quoi (fin)": "what (end)", "la fin du mot « quoi »": "the end of the word ‘what’", "aussi": "too",
    "à présent": "now", "être à": "be at", "maison": "house", "regarder": "look", "thé": "tea", "le thé": "tea", "venir": "come",

    "demain": "tomorrow", "l’ordinateur": "a computer", "le téléphone": "a telephone", "le film": "a film", "l’avion": "a plane", "le téléphone portable": "a mobile phone", "le réfrigérateur": "a fridge", "le tramway": "a tram", "l’hippocampe": "the seahorse", "l’hippopotame": "the hippopotamus", "la semaine": "the week", "décembre": "December", "lundi": "Monday", "mercredi": "Wednesday", "ne pas avoir": "not have", "quoi": "what", "aujourd’hui": "today", "l’herbe verte": "green grass", "lire un livre": "read a book", "il pleut": "it is raining",
    "le volcan": "volcano", "le paysage": "landscape", "l’adulte": "grown-up", "la taille": "size", "le buffle": "water buffalo", "le petit oiseau": "little bird", "le cheval de bois": "wooden horse", "la rizière": "rice field", "le nuage blanc": "white cloud", "attention !": "be careful!", "bonjour": "hello", "l’ami, l’amie": "friend", "je t’aime": "I love you", "la Chine": "China", "le train": "train", "le panda": "the panda",
    "arbre (ici, du bois) + cheval": "tree (here, wood) + horse", "bambou + un petit": "bamboo + a small", "qui termine le mot": "to end the word", ", deux signes qui veulent dire « ami »": ", two signs that mean ‘friend’", "remercier, deux fois": "thank, twice", "maman, deux fois": "mum, twice", "papa, deux fois": "dad, twice",
    "houo-chane": "hwor-shan", "chane-chouei": "shan-shway", "da-jenn": "dah-ren", "da-siao": "dah-shyow", "chouei-niou": "shway-nyoh", "siao-niao": "shyow-nyow", "mou-ma": "moo-mah", "da-mi": "dah-mee", "chouei-tiène": "shway-tyen", "baï-yunn": "bye-yoon", "djou-dzeu": "joo-dzuh", "siao-sine": "shyow-shin", "ni hao": "nee how", "peung-yo-ou": "pung-yoh", "sié-sié": "shyeh-shyeh", "ma-ma": "mah-mah", "ba-ba": "bah-bah", "ouo aï ni": "wor eye nee", "djong-gouo": "joong-gwor", "houo-tcheu": "hwor-chuh", "gouo-ouang": "gwor-wahng", "siong-mao": "shyoong-mow",

    "Un seul trait pour dire un.": "Just one stroke to say one.", "Deux traits pour dire deux.": "Two strokes to say two.", "Trois traits pour dire trois.": "Three strokes to say three.", "Une personne vue de côté, qui marche.": "A person seen from the side, walking.", "Une bouche grande ouverte.": "A mouth, wide open.", "Le soleil : un rond avec un point, devenu carré.": "The sun: a circle with a dot, turned square.", "Un croissant de lune.": "A crescent moon.", "Trois sommets de montagne.": "Three mountain tops.", "Une rivière qui coule, avec ses remous.": "A flowing river, with its ripples.", "Des flammes qui montent.": "Flames going up.", "Un arbre : le tronc, les branches et les racines.": "A tree: the trunk, the branches and the roots.", "Une personne qui écarte grand les bras.": "A person with arms stretched wide.", "Un signe au-dessus de la ligne.": "A mark above the line.", "Un signe en dessous de la ligne.": "A mark below the line.", "Un œil, dessiné debout.": "An eye, drawn standing up.", "Une tête de mouton avec ses deux cornes.": "A sheep’s head with its two horns.", "Des gouttes qui tombent du ciel.": "Drops falling from the sky.", "Des champs séparés par des chemins.": "Fields with paths in between.", "Deux tiges de bambou avec leurs feuilles.": "Two bamboo stems with their leaves.",

    "le trait couché": "the lying stroke", "Le trait couché : de gauche à droite.": "The lying stroke: from left to right.", "le trait debout": "the standing stroke", "Le trait debout : de haut en bas.": "The standing stroke: from top to bottom.", "la glissade à gauche": "the slide to the left", "La glissade : elle descend vers la gauche.": "The slide: it goes down to the left.", "la glissade à droite": "the slide to the right", "L’autre glissade : elle descend vers la droite.": "The other slide: it goes down to the right.", "le point": "the dot", "Le point : une petite goutte d’encre.": "The dot: a little drop of ink.", "le trait qui remonte": "the rising stroke", "Le trait qui remonte : vers la droite, en montant.": "The rising stroke: up to the right.", "le coin": "the corner", "Le coin : on va à droite, puis on tourne vers le bas.": "The corner: go right, then turn down.", "le crochet": "the hook", "Le crochet : on descend, et hop, un petit crochet.": "The hook: go down and, hop, a little hook.",
    "De haut en bas": "From top to bottom", "On commence en haut, on finit en bas.": "Start at the top, finish at the bottom.", "De gauche à droite": "From left to right", "On commence à gauche, on finit à droite.": "Start on the left, finish on the right.", "Le couché avant le debout": "Lying before standing", "Quand deux traits se croisent, le trait couché passe presque toujours d’abord.": "When two strokes cross, the lying one almost always goes first.", "L’extérieur avant l’intérieur": "Outside before inside", "On construit la maison avant de la remplir.": "Build the house before you fill it.", "On ferme la porte en dernier": "Close the door last", "On entre dans la maison, et on ferme la porte en dernier.": "Go into the house, and close the door last.", "Le milieu avant les côtés": "Middle before sides", "Ici, le grand trait du milieu d’abord, puis les deux côtés. Pour le feu, c’est le contraire : le milieu vient après.": "Here, the big middle stroke first, then the two sides. For fire, it is the other way round: the middle comes after.",
    "montant": "rising", "creux": "dipping", "descendant": "falling", "ton {x}": "{x} tone", "le chanvre": "hemp", "gronder": "scold",
    "Le premier ton est plat : la voix reste en haut, comme si tu chantais une note.": "The first tone is flat: your voice stays high, as if you were singing one note.", "Le deuxième ton monte, comme quand tu demandes : quoi ?": "The second tone rises, as when you ask: what?", "Le troisième ton descend puis remonte, comme une vallée.": "The third tone goes down, then up again, like a valley.", "Le quatrième ton tombe d’un coup, comme quand tu dis : non !": "The fourth tone drops all at once, as when you say: no!",

    "Les gestes du pinceau": "Brush moves", "couché, debout, glissades": "lying, standing, slides", "Encore des gestes": "More moves", "point, coin, crochet": "dot, corner, hook", "Un, deux, trois": "One, two, three", "Dix et le bonhomme": "Ten and the little person", "Grand et petit": "Big and small", "La montagne": "The mountain", "Le soleil et la lune": "The sun and the moon", "L’arbre et la terre": "Tree and earth", "Le feu et l’eau": "Fire and water", "Le ciel": "The sky", "Au milieu du champ": "In the middle of the field", "Le grand rouleau": "The big scroll", "tout ce que tu sais déjà": "everything you know already",
    "Le pinceau danse": "The brush dances", "Compter jusqu’à dix": "Count to ten", "Les quatre tons": "The four tones", "la musique du chinois": "the tune of Chinese", "L’encre de la nature": "Nature in ink", "Grand, petit, dessus, dessous": "Big, small, above, below", "La famille et le corps": "Family and body", "Les animaux": "Animals", "La pluie sur les champs": "Rain on the fields", "Le jardin de bambous": "The bamboo garden", "Bonjour, merci": "Hello, thank you", "Je t’aime": "I love you", "Le pays du milieu": "The middle country", "Le secret du panda": "The panda’s secret",
    "Le trait couché": "The lying stroke", "un grand trait": "one big stroke", "Le trait debout": "The standing stroke", "de haut en bas": "from top to bottom", "La glissade": "The slide", "zou, vers le bas": "whoosh, down it goes", "Le petit point": "The little dot", "une goutte d’encre": "a drop of ink", "L’arbre et le bonhomme": "The tree and the little person",
    "Les caractères s’additionnent": "Characters add up", "Les clés du sens": "Keys to the meaning", "l’eau, la main, la parole": "water, hand, speech", "Les grands nombres et les jours": "Big numbers and days", "Les mots à deviner": "Guess the word", "Les presque pareils": "Almost the same", "Les familles de sons": "Sound families", "Les pièges des tons": "Tone traps", "Les premières phrases": "First sentences", "Les mots qui comptent": "Words that count", "Qui ? Quoi ? À qui ?": "Who? What? Whose?", "Le thé du panda": "The panda’s tea", "lire une histoire": "read a story", "L’épreuve du grand maître": "The grand master’s test", "tout mélangé, de mémoire": "all mixed up, from memory",

    /* ---------- la page et les consignes ---------- */
    "Revenir en arrière": "Go back", "Réglages": "Settings", "Réécouter": "Hear it again", "Couper le son": "Mute the sound", "Remettre le son": "Turn the sound back on", "Écouter": "Listen", "La feuille où tracer au pinceau": "The sheet to paint on",
    "Le pinceau du panda": "The panda’s brush", "Apprends à écrire en chinois": "Learn to write in Chinese", "Le pinceau": "The panda’s", "du panda": "brush",
    "Bao le panda te prête son pinceau. Trait après trait, dans le bon ordre, tu vas écrire comme en Chine.": "Bao the panda lends you his brush. Stroke by stroke, in the right order, you will write as people do in China.",
    "Les gestes du pinceau et les premiers caractères": "Brush moves and the first characters", "60 caractères, les tons, le pinyin et des mots": "60 characters, the tones, pinyin and some words", "Des petits traits et des images": "Little strokes and pictures", "Douze grandes missions : clés, mots, tons et phrases": "Twelve big missions: keys, words, tones and sentences",
    "Rien ne quitte cet appareil : ton carnet reste ici.": "Nothing leaves this device: your notebook stays here.", "Mon carnet": "My notebook", "Le panda choisit": "The panda chooses",
    "Un paquet de cartes pour toi !": "A pack of cards for you!", "Ouvre-le dans ton album des sciences": "Open it in your science album", "Tes caractères sont rangés dans ton carnet.": "Your characters are safe in your notebook.", "L’étape suivante": "Next step",
    "Ton carnet est encore blanc. Chaque caractère réussi viendra s’y ranger, écrit de ta main.": "Your notebook is still blank. Every character you get right will go in it, in your own writing.",
    "Les premiers caractères": "The first characters", "Les grandes missions": "The big missions", "Le chemin suivant": "The next path", "Le tout petit chemin": "The tiny path", "Le chemin du panda": "The panda’s path", "Mon carnet de calligraphie": "My calligraphy notebook",
    "Pas de voix chinoise. On dit à peu près « {x} »": "No Chinese voice. It sounds a bit like ‘{x}’", "Je n’ai pas de voix chinoise ici.": "I have no Chinese voice here.", "Ça se dit à peu près :": "It sounds a bit like:", "Ça se dit à peu près « {x} ».": "It sounds a bit like ‘{x}’.", "à peu près « {x} »": "a bit like ‘{x}’",
    "Ce trait-là viendra après. D’abord celui-ci.": "That stroke comes later. This one first.", "Pas encore celui-là ! Regarde lequel vient d’abord.": "Not that one yet! Look which comes first.", "Celui-là est déjà tracé. Maintenant, c’est celui-ci.": "That one is done already. Now it is this one.", "Ce trait-là, tu l’as déjà fait. Regarde le suivant.": "You have done that stroke already. Look at the next one.", "Dans l’autre sens ! Le pinceau part du point rouge.": "The other way! The brush starts at the red dot.", "On part de l’autre bout. Regarde le pinceau.": "Start from the other end. Watch the brush.", "Presque ! Regarde le pinceau, puis essaie encore.": "Almost! Watch the brush, then try again.", "Pas tout à fait. Regarde bien, tu vas y arriver.": "Not quite. Look closely, you can do it.",
    "Très beau !": "Beautiful!", "Quel coup de pinceau !": "What a brush stroke!", "Magnifique !": "Wonderful!", "Quel beau trait !": "What a lovely stroke!",
    "Touche le bouton vert pour continuer.": "Tap the green button to carry on.", "Pose le pinceau sur le point rouge, et glisse jusqu’au bout du trait.": "Put the brush on the red dot, and slide to the end of the stroke.",
    "Regarde, puis suis le trait rouge.": "Watch, then follow the red stroke.", "Regarde le pinceau, puis suis le trait rouge.": "Watch the brush, then follow the red stroke.", "Pars du point rouge.": "Start at the red dot.", "Encore une fois : {x}.": "One more time: {x}.", "C’est {x}.": "That is {x}.", "Oui ! C’est {x}.": "Yes! It is {x}.",
    "Voici <1>{x}</1>. Regarde le pinceau, puis suis le trait rouge.": "Here is <1>{x}</1>. Watch the brush, then follow the red stroke.", "Voici {x}.": "Here is {x}.",
    "Encore une fois : <1>{x}</1>. Pars du point rouge.": "One more time: <1>{x}</1>. Start at the red dot.", "Tu te souviens ?": "Do you remember?", "Tu te souviens ? {x}.": "Do you remember? {x}.", "Tu te souviens ? <1>{x}</1>. Pars du point rouge.": "Do you remember? <1>{x}</1>. Start at the red dot.",
    "Voici <1>{x}</1> : <2>{=p}</2>. Regarde l’ordre des {n} traits, puis écris-le sans modèle.": "Here is <1>{x}</1>: <2>{p}</2>. Watch the order of the {n} strokes, then write it without a model.", "Voici <1>{x}</1> : <2>{=p}</2>. Regarde l’ordre des {n} trait, puis écris-le sans modèle.": "Here is <1>{x}</1>: <2>{p}</2>. Watch the stroke, then write it without a model ({n} stroke).",
    "Regarde l’ordre des traits, puis écris-le sans modèle.": "Watch the order of the strokes, then write it without a model.",
    "Le panda se demande si tu te souviens…": "The panda wonders if you remember…", "De mémoire !": "From memory!", "Écris <1>{x}</1>, <2>{=p}</2>.": "Write <1>{x}</1>, <2>{p}</2>.", "Pour écrire le mot « {x} » : <1>{x2}</1>, <2>{=p}</2>.": "To write the word ‘{x}’: <1>{x2}</1>, <2>{p}</2>.", "Pour écrire le mot : {x}, trace : {x2}.": "To write the word: {x}, draw: {x2}.", "Écris : {x}.": "Write: {x}.",
    "<1/> <2>{=p}</2> : {x}.": "<1/> <2>{p}</2>: {x}.", "<1>{=p}</1> : {x}.": "<1>{p}</1>: {x}.",
    "Où est <1>{x}</1> ? Touche le bon caractère.": "Where is <1>{x}</1>? Tap the right character.", "Où est {x} ? Touche le bon caractère.": "Where is {x}? Tap the right character.", "Oui ! <1/> : {x}.": "Yes! <1/>: {x}.",
    "Ça, c’est <1>{x}</1>. Cherche encore {x2}.": "That is <1>{x}</1>. Keep looking for {x2}.", "Ça, c’est {x}. Cherche encore {x2}.": "That is {x}. Keep looking for {x2}.",
    "En chinois, {x} s’écrit comme ça. Où est <1>{x2}</1> ?": "In Chinese, {x} is written like this. Where is <1>{x2}</1>?", "Où est {x} ? Touche la bonne image.": "Where is {x}? Tap the right picture.",
    "Oui ! C’est <1>{x}</1>.": "Yes! It is <1>{x}</1>.", "Ça, c’est <1>{x}</1>. Touche l’autre image.": "That is <1>{x}</1>. Tap the other picture.", "Ça, c’est {x}. Touche l’autre image.": "That is {x}. Tap the other picture.", "Touche l’autre image.": "Tap the other picture.",
    "Regarde le grand signe. Touche <1>le même</1>, en dessous.": "Look at the big sign. Tap <1>the same one</1>, below.", "Regarde le grand signe. Touche le même, en dessous.": "Look at the big sign. Tap the same one, below.",
    "Ça, c’est <1>{x}</1>. Il n’est pas pareil que le grand. Touche l’autre.": "That is <1>{x}</1>. It is not the same as the big one. Tap the other.", "Ça, c’est {x}. Il n’est pas pareil que le grand. Touche l’autre.": "That is {x}. It is not the same as the big one. Tap the other.", "Il n’est pas pareil que le grand. Touche l’autre.": "It is not the same as the big one. Tap the other.",
    "Touche une carte pour l’écouter.": "Tap a card to hear it.", "Que veut dire ce caractère ?": "What does this character mean?", "Que veut dire ce caractère ? {x}, ou {x2}, ou {x3} ?": "What does this character mean? {x^}, {x2}, or {x3}?",
    "Oui ! <1/> <2>{=p}</2> veut dire <3>{x}</3>.": "Yes! <1/> <2>{p}</2> means <3>{x}</3>.", "Pas celui-là. Regarde bien sa forme…": "Not that one. Look closely at its shape…",
    "Comment se lit <1>{x}</1> ?": "How do you read <1>{x}</1>?", "Comment se lit <1>{x}</1> ? Attention au ton.": "How do you read <1>{x}</1>? Mind the tone.", "Comment se lit {x} ?": "How do you read {x}?", "Comment se lit {x} ? Attention au ton.": "How do you read {x}? Mind the tone.",
    "Oui ! <1>{=p}</1>, au ton {x}.": "Yes! <1>{p}</1>, with the {x} tone.", "Le bon son, mais pas le bon ton. Essaie encore.": "The right sound, but not the right tone. Try again.", "Ce n’est pas ce son-là. Essaie encore.": "It is not that sound. Try again.",
    "Regarde le pinceau… Combien de traits pour écrire <1>{x}</1> ?": "Watch the brush… How many strokes does it take to write <1>{x}</1>?", "Regarde le pinceau… Combien de traits pour écrire {x} ?": "Watch the brush… How many strokes does it take to write {x}?",
    "Oui, {n} trait ! Compte avec le panda.": "Yes, {n} stroke! Count with the panda.", "Oui, {n} traits ! Compte avec le panda.": "Yes, {n} strokes! Count with the panda.", "Regarde encore, et compte chaque coup de pinceau.": "Look again, and count each brush stroke.",
    "Une énigme ! Pour écrire <1>{x}</1>, lequel de ces deux traits rouges trace-t-on d’abord ?": "A riddle! To write <1>{x}</1>, which of these two red strokes comes first?", "Une énigme ! Pour écrire {x}, lequel de ces deux traits rouges trace-t-on d’abord ?": "A riddle! To write {x}, which of these two red strokes comes first?",
    "Regarde bien le pinceau.": "Watch the brush closely.", "Voilà une règle : <1>{x}</1>.": "Here is a rule: <1>{x}</1>.", "Regarde.": "Look.",
    "Relie chaque caractère à son sens : touche un caractère, puis un mot.": "Match each character to its meaning: tap a character, then a word.", "De haut en bas, les mots sont :": "From top to bottom, the words are:", "De haut en bas, les mots sont : {x}, {x2}, {x3}.": "From top to bottom, the words are: {x}, {x2}, {x3}.", "De haut en bas, les mots sont : {x}, {x2}, {x3}, {x4}.": "From top to bottom, the words are: {x}, {x2}, {x3}, {x4}.",
    "Touche d’abord un caractère, à gauche.": "Tap a character first, on the left.", "Pas ensemble, ces deux-là. Essaie un autre mot.": "Those two do not go together. Try another word.",
    "Le chinois chante ! Le même son change de sens selon sa musique : ce sont les <1>quatre tons</1>. Touche chaque carte.": "Chinese sings! The same sound changes its meaning with its tune: these are the <1>four tones</1>. Tap each card.", "Le chinois chante ! Le même son change de sens selon sa musique : ce sont les quatre tons. Touche chaque carte.": "Chinese sings! The same sound changes its meaning with its tune: these are the four tones. Tap each card.",
    "Dessine la musique de <1>{=p}</1> : un seul geste, de gauche à droite, comme son petit accent.": "Draw the tune of <1>{p}</1>: one single move, from left to right, like its little accent.", "Dessine le ton.": "Draw the tone.", "Un grand geste, sur toute la feuille !": "A big move, right across the sheet!", "De gauche à droite, comme quand on lit.": "From left to right, as when you read.",
    "Ça, c’est le ton {x}. Regarde l’accent de <1>{=p}</1> et suis le chemin rouge.": "That is the {x} tone. Look at the accent of <1>{p}</1> and follow the red path.", "Oui ! <1>{=p}</1> est au ton <2>{x}</2>.": "Yes! <1>{p}</1> has the <2>{x}</2> tone.",
    "{x} + {x2}": "{x} + {x2}", "Compose le mot <1>{x}</1> : {x2}.": "Make the word <1>{x}</1>: {x2}.", "Compose le mot <1>{x}</1> : bambou + un petit <2/> qui termine le mot.": "Make the word <1>{x}</1>: bamboo + a small <2/> to end the word.", "Compose le mot <1>{x}</1> : <2/> + <3/>, deux signes qui veulent dire « ami ».": "Make the word <1>{x}</1>: <2/> + <3/>, two signs that mean ‘friend’.", "Compose le mot : {x}.": "Make the word: {x}.",
    "<1>{x}</1> se dit <2>{=p}</2>.": "<1>{x^}</1> is <2>{p}</2>.", "<1>{x}</1> se dit <2>{=p}</2>. À peu près « {x2} ».": "<1>{x^}</1> is <2>{p}</2>. It sounds a bit like ‘{x2}’.",
    "<1>{x}</1> se dit <2>{=p}</2>. Deux tons creux de suite : le premier se met à monter, on entend <3>{=q}</3>.": "<1>{x^}</1> is <2>{p}</2>. Two dipping tones in a row: the first one starts to rise, and you hear <3>{q}</3>.", "<1>{x}</1> se dit <2>{=p}</2>. À peu près « {x2} ». Deux tons creux de suite : le premier se met à monter, on entend <3>{=q}</3>.": "<1>{x^}</1> is <2>{p}</2>. It sounds a bit like ‘{x2}’. Two dipping tones in a row: the first one starts to rise, and you hear <3>{q}</3>.",
    "veut dire « {x} ». Il faut : {x2}.": "means ‘{x}’. You need: {x2}.", "veut dire « {x} ». Il faut : bambou + un petit <1/> qui termine le mot.": "means ‘{x}’. You need: bamboo + a small <1/> to end the word.", "veut dire « {x} ». Il faut : <1/> + <2/>, deux signes qui veulent dire « ami ».": "means ‘{x}’. You need: <1/> + <2/>, two signs that mean ‘friend’.",
    "viendra après.": "comes later.", "{x} viendra après.": "{x} comes later.", "横 竖 撇 捺 et": "横 竖 撇 捺 and", "点 提 折 钩 et": "点 提 折 钩 and",
    "Oui ! <1/> + <2/> : « ne pas être ».": "Yes! <1/> + <2/>: ‘not be’.", "De mémoire ! Écris : est-ce que ?": "From memory! Write: yes or no?", "Compose le mot : attention !": "Make the word: be careful!",
    "<1>{=p}</1> : « {x} ». {n}, c’est {n2} dizaines et {n3}.": "<1>{p}</1>: ‘{x}’. {n} is {n2} tens and {n3}.", "<1>{=p}</1> : « {x} ». {n}, c’est {n2} centaines, {n3} dizaines et {n4}.": "<1>{p}</1>: ‘{x}’. {n} is {n2} hundreds, {n3} tens and {n4}.",
    "{x} viendra après. {n}, c’est {n2} dizaines et {n3}.": "{x} comes later. {n} is {n2} tens and {n3}.", "{x} viendra après. {n}, c’est {n2} centaines, {n3} dizaines et {n4}.": "{x} comes later. {n} is {n2} hundreds, {n3} tens and {n4}.", "Réponse {n}": "Answer {n}", "Ou : {x}": "Or: {x}", "Ou :": "Or:",
    "Lis dans l’ordre :": "Read it in order:", "{x}-dix-{x2}": "{x}-ten-{x2}", "{x}-cent-{x2}-dix-{x3}": "{x}-hundred-{x2}-ten-{x3}", ": {x}, donc {n}.": ": {x}, so {n}.", "Oui ! <1/><2/><3/> : {x}, donc {n}.": "Yes! <1/><2/><3/>: {x}, so {n}.", "Oui ! <1/><2/><3/><4/><5/> : {x}, donc {n}.": "Yes! <1/><2/><3/><4/><5/>: {x}, so {n}.", "<1/><2/><3/> : {x}, donc {n}.": "<1/><2/><3/>: {x}, so {n}.", "<1/><2/><3/><4/><5/> : {x}, donc {n}.": "<1/><2/><3/><4/><5/>: {x}, so {n}.",
    "Écris {n} en chinois.": "Write {n} in Chinese.", "{n}, c’est {n2} dizaines et {n3}.": "{n} is {n2} tens and {n3}.", "{n}, c’est {n2} centaines, {n3} dizaines et {n4}.": "{n} is {n2} hundreds, {n3} tens and {n4}.", "{n} se dit {x}.": "{n} is said {x}.",
    "Révision terminée": "Practice finished", "Étape réussie": "Step complete", "Retour au chemin": "Back to the path", "La suite du chemin": "On along the path", "Révision terminée. Bravo !": "Practice finished. Well done!", "Étape réussie.": "Step complete.", "Tu as gagné un paquet de cartes.": "You have won a pack of cards.", "Pour continuer, touche le bouton rouge.": "To carry on, tap the red button.",
    "Choisis une étape.": "Choose a step.", "Touche l’image où le panda t’attend.": "Tap the picture where the panda is waiting for you.", "Le panda t’attend devant celle-ci : {x}.": "The panda is waiting for you at this one: {x}.", "réussie": "done", "su {n} sur {n2}": "known {n} out of {n2}",
    "de ta main": "in your hand", "le modèle": "the model", "Le retracer": "Draw it again",
    "<1>Voix chinoise : trouvée</1> ({=v}). Le panda dit chaque caractère en chinois.": "<1>Chinese voice: found</1> ({v}). The panda says each character in Chinese.",
    "<1>Il n’y a pas de voix chinoise sur cet appareil.</1> Le panda ne peut pas dire les mots en chinois : il affiche le pinyin et une aide de prononciation « à la française ». Pour l’entendre, ajoute une voix « chinois (Chine) » dans les réglages de synthèse vocale de l’appareil.": "<1>There is no Chinese voice on this device.</1> The panda cannot say the words in Chinese: it shows the pinyin and an English-style hint for the sound. To hear it, add a ‘Chinese (China)’ voice in the text-to-speech settings of the device.",
    "Cet appareil ne sait pas lire à voix haute : les consignes restent écrites.": "This device cannot read aloud: the instructions stay written.", "Essayer la voix": "Try the voice", "Lire les consignes à voix haute": "Read the instructions aloud", "Changer d’âge": "Change age", "Effacer ce chemin et son carnet": "Erase this path and its notebook", "Effacer le chemin et le carnet des {n} ans": "Erase the path and the notebook for age {n}",
    "Tracés et ordre des traits : hanzi-writer-data (David Chanin), d’après Make Me a Hanzi et les polices Arphic, sous Arphic Public License. <1>Source et licence</1>.": "Stroke shapes and order: hanzi-writer-data (David Chanin), from Make Me a Hanzi and the Arphic fonts, under the Arphic Public License. <1>Source and licence</1>.",
    "Bonjour ! En chinois, on dit :": "Hello! In Chinese, we say:", "Mais je n’ai pas de voix chinoise ici.": "But I have no Chinese voice here.", "Vraiment tout effacer ? Touche encore pour confirmer.": "Really erase everything? Tap again to confirm."
  };
  Object.keys(M).forEach(function (k) { T[k] = M[k]; if (/«/.test(k)) fait(voix(k), M[k]); });
  // les nombres tirés au hasard, dits sans voix chinoise : « eur-cheu-sane »
  var CH = '二三四五六七八九'.split(''), D = SONS['十'], C = SONS['百'];
  CH.forEach(function (a) { CH.forEach(function (b) { if (a === b) return; var f = SONS[a][0] + '-' + D[0] + '-' + SONS[b][0], e = SONS[a][1] + '-' + D[1] + '-' + SONS[b][1]; fait(f, e);
    CH.forEach(function (c) { if (c !== a && c !== b) fait(SONS[c][0] + '-' + C[0] + '-' + f, SONS[c][1] + '-' + C[1] + '-' + e); }); }); });
  fait('le mot « {x} »', 'the word ‘{x}’'); fait('le mot {x}', 'the word {x}'); fait('veut dire {x} . Il faut : bambou + un petit qui termine le mot.', 'means {x}. You need: bamboo + a small one to end the word.'); fait('veut dire {x} . Il faut : + , deux signes qui veulent dire ami .', 'means {x}. You need: two signs that mean friend.');
  fait('ma-ma', 'mah-mah'); fait('chenn-meu', 'shun-muh'); fait('{=s} : {x}, donc {n}.', '{s}: {x}, so {n}.');

  // tous les tons d'une syllabe : les mauvaises réponses de « Quel ton ? »
  var tons = []; Object.keys(PAR).forEach(function (p) { var q = sansTon(p); Array.from(q).forEach(function (l, i) { if (VOY[l]) Array.from(VOY[l]).forEach(function (t) { tons.push(q.slice(0, i) + t + q.slice(i + 1)); }); }); });
  var garde = tons.concat(Object.keys(PAR).concat('héng shù piě nà diǎn tí zhé gōu má mà huǒshān shānshuǐ dàren dàxiǎo shuǐniú xiǎoniǎo mùmǎ dàmǐ shuǐtián báiyún zhúzi xiǎoxīn péngyou xièxie māma bàba Zhōngguó huǒchē guówáng xióngmāo míngtiān diànnǎo diànhuà diànyǐng fēijī shǒujī bīngxiāng diànchē hǎimǎ hémǎ xīngqī sānyuè wǔyuè shí’èryuè xīngqīyī xīngqīsān xīngqīsì méiyǒu shénme jīntiān qīngcǎo kànshū xiàyǔ haǒ lìu'.split(' '),
    ['wǒ ài nǐ', 'nǐ hǎo', 'ní hǎo', 'nì hǎo', 'nī hǎo', 'xiáo niǎo']));
  Langues.textes('en', 'jeu-chinois', T, {
    composes: faits, pareil: pinyins, avec: ['ecriture'],
    // le pinyin ne se traduit pas ; les lignes de SOURCE et de construire.js ne se montrent pas ; une ligne de grands.js est coupée par le jeu
    garde: garde,
    ignore: ['construire\\.js', 'hanzi-writer', 'Make Me a Hanzi$', 'Shaunak', 'radStrokes', '^\\S [^ ]+ \\d \\d+ ', '^caractères, version$', '^[\\u4e00-\\u9fff]+ [^ ]+ .*\\|', 'class="', '^> Lire les consignes', 'aria-label="Réponse']
  });
})();
