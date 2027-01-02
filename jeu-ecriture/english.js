// My handwriting book: the English course (ticket K52). Not a translation of the French pages: it follows English spelling.
// Order: National curriculum in England, English programmes of study (handwriting, years 1 to 6) and English Appendix 1: Spelling. See outils-jeux/sources.md.
// ★ uses the same pages as in French (lines, circles, capitals, numbers). Steps 1 to 5 are here; saved apart, in the series « e ». Checked by verifier.js.
// Every text of this file is already in English: jeu.js shows it with lang="en" and gives it to an English voice.
(function () {
  'use strict';
  var M = window.Modeles, GAP = '……', THREE = ['pointille', 'cote', 'memoire'], TWO = ['pointille', 'cote'], LEARN = ['cote', 'memoire'], THINK = ['question'], HEAR = ['dictee'];
  function ask(txt, text, help, yes, traps, say) { return M.fiche('cur', txt, '', '', { q: { texte: text, dit: say || text, aide: help, oui: yes, pieges: traps || {} } }); }
  // a word to find in a sentence: the voice reads the whole sentence (the traps sound the same)
  function gap(txt, s, help, yes, traps) { return ask(txt, s, help, yes, traps, 'Write the word: ' + txt + '. ' + s.replace(GAP, txt)); }
  // a word to build: what is given, then the gap
  function build(txt, from, help, yes, traps) { return ask(txt, from + ' → ' + GAP, help, yes, traps, from.replace(/ \+ -?/g, ', plus ') + '. Your turn to write it.'); }
  // the tail of the dog → the dog's tail
  function whose(txt, thing, who, help, yes, traps) { return ask(txt, 'the ' + thing + ' of the ' + who + ' → the ' + GAP + ' ' + thing, help, yes, traps, 'The ' + thing + ' of the ' + who + '. Write it the short way: the …, your turn, … ' + thing + '.'); }
  // a word said aloud, with its meaning
  function spell(txt, def, help, traps) { return ask(txt, def, help, 'Yes: ' + txt + '. ' + help, traps, 'Write the word: ' + txt + '. ' + def); }
  function many(one, txt, help, yes, traps) { return ask(txt, 'One ' + one + ', two ' + GAP, help, yes, traps, 'One ' + one + ', two… Write what comes next.'); }
  function words(phases, id, title, under, view, list) { return { id: id, titre: title, sous: under, vue: view, phases: phases, fiches: M.serie('cur', list) }; }
  function think(id, title, under, view, list, phases) { return { id: id, titre: title, sous: under, vue: view, phases: phases || THINK, fiches: list }; }

  var S = 'For more than one, we usually add s.', ES = 'After s, x, sh or ch, we add es: you can hear it.', MORE = 'There are two: the ending is missing.',
    CUT = 'The little mark goes where the letters are missing.', DOUBLE = 'Short vowel, one consonant: we double it before -ing or -ed.', DROP = 'The silent e goes away before -ing or -ed.';

  M.ETAPES.e = [
    /* ---------- step 1: year 1 ---------- */
    words(THREE, 'down', 'Down and flick', 'i t u l', 'i', ['i', 't', 'u', 'l']),
    words(THREE, 'curly', 'Round letters', 'c o a d g q', 'c', ['c', 'o', 'a', 'd', 'g', 'q']),
    words(THREE, 'curves', 'Loops and curves', 'e s f', 'e', ['e', 's', 'f']),
    words(THREE, 'humps', 'Hump letters', 'n m h b r p k', 'n', ['n', 'm', 'h', 'b', 'r', 'p', 'k']),
    words(THREE, 'zigzag', 'Zigzags and tails', 'v w x z y j', 'v', ['v', 'w', 'x', 'z', 'y', 'j']),
    words(TWO, 'first', 'My first words', 'sun hat dog pin bed', 'hi', ['sun', 'hat', 'dog', 'pin', 'bed']),
    words(TWO, 'pairs', 'Two letters, one sound', 'sh ch th ng ck', 'sh', ['ship', 'chin', 'moth', 'ring', 'duck']),
    words(LEARN, 'tricky', 'Tricky words', 'the was you said they', 'the', ['was', 'you', 'the', 'said', 'they']),
    { id: 'name', titre: 'My name', sous: 'With its capital letter', phases: THREE, prenom: true, fiches: [] },
    words(HEAR, 'hear1', 'Listen and write', 'Short words', 'ab', ['mum', 'pet', 'fox', 'log', 'jam', 'bus']),
    think('plural', 'One, or two?', 's or es', 'es', [
      many('cat', 'cats', S, 'One cat, two cats: we add s.', { cat: MORE }), many('dog', 'dogs', S, 'One dog, two dogs: we add s, even if it sounds like z.', { dog: MORE, dogz: 'It sounds like z, but we write s.' }),
      many('box', 'boxes', ES, 'One box, two boxes: after x, we add es.', { boxs: ES, box: MORE }), many('hat', 'hats', S, 'One hat, two hats: we add s.', { hat: MORE }),
      many('wish', 'wishes', ES, 'One wish, two wishes: after sh, we add es.', { wishs: ES, wish: MORE }), many('bus', 'buses', ES, 'One bus, two buses: after s, we add es.', { buss: ES, bus: MORE })]),

    /* ---------- step 2: year 2 ---------- */
    words(THREE, 'caps1', 'Capital letters (1)', 'L M N A C E', 'A', ['L', 'M', 'N', 'A', 'C', 'E']),
    words(THREE, 'caps2', 'Capital letters (2)', 'I J P B R S', 'B', ['I', 'J', 'P', 'B', 'R', 'S']),
    words(THREE, 'joins', 'Joins from the top', 'After o, v, w, b and r', 'ow', ['oo', 'ow', 'wh', 've', 'br', 'ra']),
    words(['cote'], 'lines', 'Sentences', 'A capital letter, a full stop', 'Aa', ['Ben can run.', 'I like jam.', 'My dog naps.', 'Sam is six.']),
    think('magic', 'The magic e', 'It makes the vowel say its name', 'ae', [
      spell('cake', 'We eat it on a birthday.', 'The e at the end is silent: it makes the a say its name.', { caik: 'Here, the long a is written with a magic e.' }),
      spell('bike', 'It has two wheels.', 'The e at the end is silent: it makes the i say its name.', { bik: 'The magic e is missing at the end.' }),
      spell('home', 'The place where you live.', 'The e at the end is silent: it makes the o say its name.', { hoam: 'Here, the long o is written with a magic e.', hom: 'The magic e is missing at the end.' }),
      spell('cube', 'A dice has this shape.', 'The e at the end is silent: it makes the u say its name.', { cub: 'A cub is a baby bear. The magic e is missing.' }),
      spell('five', 'It comes after four.', 'The e at the end is silent: it makes the i say its name.', { fiv: 'The magic e is missing at the end.' })], HEAR),
    think('endings', 'Before -ing and -ed', 'hop, hopping', 'ing', [
      build('hopping', 'hop + -ing', DOUBLE, 'Hop, hopping: short vowel, so we double the p.', { hoping: 'Hoping comes from hope. For hop, double the p.' }),
      build('running', 'run + -ing', DOUBLE, 'Run, running: short vowel, so we double the n.', { runing: 'The u is short: double the n.' }),
      build('making', 'make + -ing', DROP, 'Make, making: the silent e goes away.', { makeing: 'The silent e goes away before -ing.' }),
      build('smiled', 'smile + -ed', DROP, 'Smile, smiled: the e is already there, we just add d.', { smileed: 'There is already an e: one is enough.' }),
      build('cried', 'cry + -ed', 'After a consonant, y changes to i before -ed.', 'Cry, cried: the y changes to i.', { cryed: 'After a consonant, the y changes to i.' }),
      build('played', 'play + -ed', 'After a vowel, the y stays.', 'Play, played: after a vowel, the y stays.', { plaied: 'There is a vowel before the y: it stays.' })]),
    think('short', 'Two words in one', 'can not, can’t', 'n’t', [
      build('can’t', 'can not', CUT, 'Can not, can’t: the mark replaces n and o.', { cant: 'The little mark is missing.' }), build('didn’t', 'did not', CUT, 'Did not, didn’t: the mark replaces the o.', { didnt: 'The little mark is missing.', 'did’nt': 'The o is missing, so the mark goes between n and t.' }),
      build('it’s', 'it is', CUT, 'It is, it’s: the mark replaces the i.', { its: '“Its tail” has no mark. But “it is” needs one.' }), build('she’ll', 'she will', CUT, 'She will, she’ll: the mark replaces w and i.', { shell: 'A shell is on the beach! The little mark is missing.' }),
      build('we’re', 'we are', CUT, 'We are, we’re: the mark replaces the a.', { were: '“Were” is another word. The little mark is missing.' })]),
    think('same2', 'They sound the same', 'sea or see?', 'ea', [
      gap('sea', 'We swim in the ' + GAP + '.', 'It is a lot of salty water.', 'The sea is full of salty water: s, e, a.', { see: 'We see with our eyes. Here, it is salty water.' }),
      gap('here', 'Come ' + GAP + ', next to me.', 'It answers the question where.', 'Here, there, where: three words for a place.', { hear: 'We hear with an ear. Here, it is a place.' }),
      gap('two', 'I have ' + GAP + ' hands.', 'It is a number.', 'Two is the number: t, w, o.', { too: '“Too” means also. Here, it is a number.', to: '“To” is for going somewhere. Here, it is a number.' }),
      gap('blew', 'The wind ' + GAP + ' my hat off.', 'Today it blows. Yesterday it…', 'It blows, it blew: this is what the wind did.', { blue: 'Blue is a colour. Here, it is what the wind did.' }),
      gap('son', 'The queen has a ' + GAP + '.', 'He is her child.', 'Her son is her child: s, o, n.', { sun: 'The sun is in the sky. Here, he is her child.' }),
      gap('night', 'Owls fly at ' + GAP + '.', 'It is the opposite of day.', 'The night comes after the day: no k.', { knight: 'A knight has a horse. Here, it is the opposite of day.' })]),
    words(HEAR, 'hear2', 'Words to know by heart', 'They do not play by the rules', 'wh', ['who', 'many', 'water', 'people', 'every', 'because']),

    /* ---------- step 3: years 3 and 4 ---------- */
    words(LEARN, 'caps3', 'Capital letters (3)', 'O D F H K G', 'G', ['O', 'D', 'F', 'H', 'K', 'G']),
    words(LEARN, 'caps4', 'Capital letters (4)', 'T V U Q X Z Y W', 'Z', ['T', 'V', 'U', 'Q', 'X', 'Z', 'Y', 'W']),
    words(['copie'], 'hide', 'I read, I hide, I write', 'Keep it in your head', 'abc', ['It is cold.', 'The hen ran.', 'Who is it?', 'Bees buzz.', 'What a day!']),
    think('prefix', 'The beginning that says no', 'un- dis- in- im- il- ir-', 'un', [
      build('unhappy', 'not happy', 'The opposite of happy begins with un-.', 'Happy, unhappy: un- means not.', { inhappy: 'Happy takes un-, not in-.' }),
      build('dislike', 'not like', 'The opposite of this verb begins with dis-.', 'Like, dislike: dis- makes the opposite.', { unlike: '“Unlike” means different from. Here, it begins with dis-.' }),
      build('inactive', 'not active', 'The opposite of active begins with in-.', 'Active, inactive: in- means not.', { unactive: 'Active takes in-, not un-.' }),
      build('impossible', 'not possible', 'In front of p or m, in- becomes im-.', 'Possible, impossible: before p, in- becomes im-.', { inpossible: 'In front of p, in- becomes im-.' }),
      build('illegal', 'not legal', 'In front of l, in- becomes il-.', 'Legal, illegal: before l, in- becomes il-. So two l’s.', { inlegal: 'In front of l, in- becomes il-.', ilegal: 'Keep the l of legal: there are two.' }),
      build('irregular', 'not regular', 'In front of r, in- becomes ir-.', 'Regular, irregular: before r, in- becomes ir-. So two r’s.', { inregular: 'In front of r, in- becomes ir-.', iregular: 'Keep the r of regular: there are two.' })]),
    think('many', 'Two, but not just s', 'Plurals that change', 'ies', [
      many('baby', 'babies', 'After a consonant, y changes to i, and we add es.', 'One baby, two babies: y changes to i.', { babys: 'After a consonant, the y changes to i.' }),
      many('leaf', 'leaves', 'In this word, f changes to v.', 'One leaf, two leaves: f changes to v.', { leafs: 'Say it: you can hear a v.' }),
      many('child', 'children', 'This word does not take an s at all.', 'One child, two children: a very old plural.', { childs: 'This word does not take an s.' }),
      many('mouse', 'mice', 'The middle of the word changes.', 'One mouse, two mice: the word changes inside.', { mouses: 'This word does not take an s: it changes inside.' }),
      many('sheep', 'sheep', 'This word does not change.', 'One sheep, two sheep: nothing changes.', { sheeps: 'This word never changes: no s.' }),
      many('potato', 'potatoes', 'This word takes es.', 'One potato, two potatoes: we add es.', { potatos: 'This word takes es.' })]),
    think('own', 'Whose is it?', 'The mark goes after the owner', 'My', [
      whose('dog’s', 'tail', 'dog', 'One dog: the mark, then s.', 'One owner, the dog: the dog’s tail.', { dogs: 'Dogs means several dogs. Here, the tail is the dog’s.', 'dogs’': 'There is only one dog: the mark comes before the s.' }),
      whose('girls’', 'room', 'girls', 'The girls: there is already an s. The mark goes after it.', 'Several owners, the girls: the girls’ room.', { 'girl’s': 'There are several girls: write girls, then the mark.' }),
      whose('boy’s', 'hat', 'boy', 'One boy: the mark, then s.', 'One owner, the boy: the boy’s hat.', { boys: 'Boys means several boys. Here, the hat is the boy’s.', 'boys’': 'There is only one boy: the mark comes before the s.' }),
      whose('men’s', 'coats', 'men', 'Men has no s: the mark, then s.', 'Men has no s: the men’s coats.', { 'mens’': 'The owners are the men: write men, then the mark.' }),
      whose('babies’', 'toys', 'babies', 'The babies: there is already an s. The mark goes after it.', 'Several owners, the babies: the babies’ toys.', { 'baby’s': 'There are several babies: write babies, then the mark.' })]),
    think('same3', 'Same sound, other spelling', 'great or grate?', 'eat', [
      gap('brake', 'Use the ' + GAP + ' to slow down.', 'A bike has two of them.', 'The brake slows the bike: b, r, a, k, e.', { 'break': 'To break is to smash. Here, it slows the bike.' }),
      gap('great', 'We had a ' + GAP + ' time.', 'It means very good.', 'A great time: very good.', { grate: 'To grate is to rub cheese. Here, it means very good.' }),
      gap('piece', 'Have a ' + GAP + ' of pie.', 'There is a pie inside this word!', 'A piece of pie: the word pie is inside.', { peace: 'Peace is the opposite of war. Here, it is some pie.' }),
      gap('meet', 'Let us ' + GAP + ' at noon.', 'It is what friends do.', 'We meet our friends: two e’s.', { meat: 'We eat meat. Here, it is what friends do.' }),
      gap('whose', 'I know ' + GAP + ' bag it is.', 'Who does it belong to?', 'Whose bag: who it belongs to.', { 'who’s': '“Who’s” means who is. Here, it is about the owner.' }),
      gap('plain', 'I like ' + GAP + ' rice.', 'It means with nothing added.', 'Plain rice: with nothing added.', { plane: 'A plane flies. Here, it means with nothing added.' })]),
    think('tion', 'The end of the word', '-tion -sion -cian -ture', 'ure', [
      spell('station', 'The train stops there.', 'The end sounds like shun, and we write tion.', { stashon: 'The end sounds like shun, but we write tion.' }),
      spell('mission', 'An astronaut goes on one.', 'After -ss, the end is written ion.', { mition: 'Here, the end is written ssion.' }),
      spell('magician', 'Someone who does magic tricks.', 'Magic ends with c: we keep it, and add ian.', { magition: 'Keep the c of magic: cian.' }),
      spell('picture', 'You can draw it or take it.', 'The end sounds like cher, and we write ture.', { picher: 'The end sounds like cher, but we write ture.' }),
      spell('treasure', 'Pirates hide it.', 'The end is written sure.', { tresure: 'There is an a hiding: e, a.' }),
      spell('vision', 'The power to see.', 'The end is written sion, with one s.', { vition: 'Here, the end is written sion.' })], HEAR),
    words(HEAR, 'hear3', 'Words to know by heart', 'Look for the silent letters', 'ough', ['island', 'enough', 'answer', 'library', 'minute', 'heart']),

    /* ---------- step 4: year 5 ---------- */
    think('ie', 'ie or ei?', 'After c, listen to the long e', 'ei', [
      spell('field', 'Cows eat grass in it.', 'The long e is often written ie.', { feild: 'There is no c before it: i first, then e.' }),
      spell('receive', 'The opposite of give.', 'After c, the long e is written ei.', { recieve: 'After c, it is e first, then i.' }),
      spell('thief', 'This person steals.', 'The long e is often written ie.', { theif: 'There is no c before it: i first, then e.' }),
      spell('ceiling', 'Look up: it is over your head.', 'After c, the long e is written ei.', { cieling: 'After c, it is e first, then i.' }),
      spell('deceive', 'To make someone believe a lie.', 'After c, the long e is written ei.', { decieve: 'After c, it is e first, then i.' }),
      spell('shield', 'A knight holds it.', 'The long e is often written ie.', { sheild: 'There is no c before it: i first, then e.' })], HEAR),
    think('ough', 'Four letters, many sounds', 'o, u, g, h', 'gh', [
      spell('bought', 'Paid for in a shop.', 'The sound or is written ough here.', { bort: 'The end of this word is written ought.' }),
      spell('rough', 'The opposite of smooth.', 'The end sounds like uff, and we write ough.', { ruff: 'The end sounds like uff, but we write ough.' }),
      spell('dough', 'A baker makes bread with it.', 'The end sounds like oh, and we write ough.', { doe: 'A doe is a female deer. Here, we write ough.' }),
      spell('cough', 'You do it when you have a cold.', 'The end sounds like off, and we write ough.', { coff: 'The end sounds like off, but we write ough.' }),
      spell('through', 'The train goes in the tunnel and out again.', 'The end sounds like oo, and we write ough.', { threw: '“Threw” comes from throw. Here, we write ough.' }),
      spell('thought', 'An idea in your head.', 'The sound or is written ough here.', { thort: 'The end of this word is written ought.' })], HEAR),
    think('silent', 'The silent letter', 'You do not hear it', 'kn', [
      spell('lamb', 'A baby sheep.', 'There is a silent b at the end.', { lam: 'There is a silent b at the end.' }), spell('knee', 'It bends in the middle of your leg.', 'There is a silent k at the start.', { nee: 'There is a silent k at the start.' }),
      spell('castle', 'A king lives in it.', 'There is a silent t in the middle.', { cassle: 'There is a silent t after the s.' }), spell('wrist', 'You wear a watch on it.', 'There is a silent w at the start.', { rist: 'There is a silent w at the start.' }),
      spell('autumn', 'The leaves fall.', 'There is a silent n at the end.', { autum: 'There is a silent n at the end.' }), spell('doubt', 'When you are not sure.', 'There is a silent b before the t.', { dout: 'There is a silent b before the t.' })], HEAR),
    think('able', '-able or -ible?', 'Is there a whole word before?', 'le', [
      build('enjoyable', 'you can enjoy it: it is', 'Enjoy is a whole word: we often add -able.', 'Enjoy, enjoyable: a whole word, then -able.', { enjoyible: 'Enjoy is a whole word: -able.' }),
      build('horrible', 'full of horror: it is', '“Horr” is not a whole word: -ible.', 'Horrible: “horr” is not a whole word, so -ible.', { horrable: '“Horr” is not a whole word: -ible.' }),
      build('breakable', 'you can break it: it is', 'Break is a whole word: we often add -able.', 'Break, breakable: a whole word, then -able.', { breakible: 'Break is a whole word: -able.' }),
      build('visible', 'you can see it: it is', '“Vis” is not a whole word: -ible.', 'Visible: “vis” is not a whole word, so -ible.', { visable: '“Vis” is not a whole word: -ible.' }),
      build('terrible', 'full of terror: it is', '“Terr” is not a whole word: -ible.', 'Terrible: “terr” is not a whole word, so -ible.', { terrable: '“Terr” is not a whole word: -ible.' })]),
    think('same4', 'Same sound, other meaning', 'past or passed?', 'led', [
      gap('passed', 'She ' + GAP + ' me the salt.', 'It is the verb to pass, yesterday.', 'To pass, she passed: it is a verb, with -ed.', { past: 'The past is the time before. Here, it is the verb to pass.' }),
      gap('past', 'We walked ' + GAP + ' the shop.', 'There is already a verb: walked.', 'We walked past the shop: the verb is walked.', { passed: 'The verb is walked. This word says where.' }),
      gap('aloud', 'Read it ' + GAP + ', please.', 'There is loud in this word.', 'Aloud: so that we can hear you. Loud is inside.', { allowed: '“Allowed” means you may. Here, we want to hear you.' }),
      gap('steel', 'The bridge is made of ' + GAP + '.', 'It is a strong metal.', 'Steel is a strong metal: two e’s.', { steal: 'To steal is to take. Here, it is a metal.' }),
      gap('guest', 'Our ' + GAP + ' sleeps here tonight.', 'Someone we invited.', 'A guest is someone we invited.', { guessed: '“Guessed” comes from guess. Here, it is a person.' })]),
    words(HEAR, 'hear4', 'Sentences to write', 'With all the punctuation', '?!', ['Where is it?', 'Run, Sam!', 'I’m here.', 'Who won?', 'It’s too hot!', 'Stop, thief!']),

    /* ---------- step 5: year 6 ---------- */
    think('ce', 'Noun with c, verb with s', 'advice, to advise', 'ce', [
      gap('advice', 'She gave me good ' + GAP + '.', 'It is a noun: some…', 'Some advice: it is a noun, with a c.', { advise: 'With an s, it is the verb. Here, it is a noun.' }),
      gap('advise', 'I ' + GAP + ' you to wait.', 'It is a verb: I…, you…', 'I advise you: it is a verb, with an s.', { advice: 'With a c, it is the noun. Here, it is a verb.' }),
      gap('practice', 'We have football ' + GAP + '.', 'It is a noun: the…', 'Football practice: it is a noun, with a c.', { practise: 'With an s, it is the verb. Here, it is a noun.' }),
      gap('practise', 'They ' + GAP + ' every day.', 'It is a verb: I…, they…', 'They practise: it is a verb, with an s in British English.', { practice: 'With a c, it is the noun. Here, it is a verb.' }),
      gap('licence', 'A pilot needs a ' + GAP + '.', 'It is a noun: a…', 'A licence: it is a noun, with a c in British English.', { license: 'With an s, it is the verb. Here, it is a noun.' })]),
    think('cious', '-cious or -tious?', 'Look at the word it comes from', 'us', [
      build('spacious', 'full of space: it is', 'Space ends with -ce: we write cious.', 'Space, spacious: from -ce to -cious.', { spatious: 'Space has a c: cious.' }),
      build('infectious', 'it gives an infection: it is', 'Infection has -tion: we write tious.', 'Infection, infectious: from -tion to -tious.', { infecious: 'Infection has -tion: tious.' }),
      build('gracious', 'full of grace: it is', 'Grace ends with -ce: we write cious.', 'Grace, gracious: from -ce to -cious.', { gratious: 'Grace has a c: cious.' }),
      build('ambitious', 'full of ambition: it is', 'Ambition has -tion: we write tious.', 'Ambition, ambitious: from -tion to -tious.', { ambicious: 'Ambition has -tion: tious.' }),
      build('cautious', 'full of caution: it is', 'Caution has -tion: we write tious.', 'Caution, cautious: from -tion to -tious.', { caucious: 'Caution has -tion: tious.' })]),
    think('ance', '-ance or -ence?', 'Look at the family', 'nce', [
      build('distance', 'distant: the', 'Distant has an a: keep it.', 'Distant, distance: the a stays.', { distence: 'Distant has an a: keep it.' }),
      build('silence', 'silent: the', 'Silent has an e: keep it.', 'Silent, silence: the e stays.', { silance: 'Silent has an e: keep it.' }),
      build('patience', 'patient: the', 'Patient has an e: keep it.', 'Patient, patience: the e stays.', { patiance: 'Patient has an e: keep it.' }),
      build('assistance', 'assistant: the', 'Assistant has an a: keep it.', 'Assistant, assistance: the a stays.', { assistence: 'Assistant has an a: keep it.' }),
      build('confidence', 'confident: the', 'Confident has an e: keep it.', 'Confident, confidence: the e stays.', { confidance: 'Confident has an e: keep it.' })]),
    think('greek', 'Words from Greek', 'ph, ch, y', 'ph', [
      spell('pyramid', 'A tomb for a pharaoh.', 'The first sound i is written y.', { piramid: 'The first sound i is written y.' }),
      spell('orchestra', 'Many musicians playing together.', 'The sound k is written ch, as in school.', { orkestra: 'The sound k is written ch here.' }),
      spell('photograph', 'You take it with a camera.', 'The sound f is written ph, twice.', { fotograph: 'The first sound f is written ph.', photograf: 'The second sound f is also written ph.' }),
      spell('architect', 'This person draws houses.', 'The sound k is written ch, as in school.', { arkitect: 'The sound k is written ch here.' }),
      spell('rhythm', 'A drum keeps it.', 'There is a silent h after the r, and no i at all.', { rythm: 'There is a silent h after the r.' }),
      spell('physics', 'The science of light and movement.', 'Ph for the sound f, then a y.', { fysics: 'The sound f is written ph.' })], HEAR),
    words(HEAR, 'hear5', 'The hardest words', 'One letter, or two?', 'cc', ['necessary', 'separate', 'definite', 'yacht', 'muscle', 'foreign']),
    words(HEAR, 'hear6', 'The big dictation', 'Think of all the rules', 'Hi!', ['They’re late.', 'Whose is it?', 'We’ve lost it.', 'Yes, I’ve won!', 'Quiet, please.'])
  ];

  function step(s) { return s.split(' ').map(function (id) { return M.page('e:' + id); }); }
  M.EN = {
    NOMS: ['', 'My first joined-up letters', 'Words, capitals and sentences', 'I spell it right', 'Tricky spellings', 'I write like an expert'],
    MARCHES: [M.MARCHES[0], step('down curly curves humps zigzag first pairs tricky name hear1 plural'), step('caps1 caps2 joins lines magic endings short same2 hear2'),
      step('caps3 caps4 hide prefix many own same3 tion hear3'), step('ie ough silent able same4 hear4'), step('ce cious ance greek hear5 hear6')],
    DES: [M.DES[0], [6, 6, 6.2, 6.3, 6.4, 6.5, 6.6, 6.8, 6.9, 6.9, 7]]
  };
})();
