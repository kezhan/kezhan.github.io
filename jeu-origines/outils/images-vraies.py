#!/usr/bin/env python3
"""python3 -I jeu-origines/outils/images-vraies.py : prend les vraies images sur Wikimedia Commons, puis réécrit vraies.js.
Une seule demande à la fois, quinze secondes entre deux, en 500 ou 960 pixels de large, et l'on attend ce que demande Retry-After. Une image déjà là n'est pas redemandée. Avec --signer : rien n'est demandé, vraies.js est réécrit pour les images déjà là.
Pour en ajouter une : une ligne dans IMAGES, sous l'id de l'histoire. Domaine public, CC0, CC BY ou CC BY-SA seulement."""
import hashlib, json, os, sys, tempfile, time, urllib.error, urllib.parse, urllib.request
ICI = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# id : (nom du fichier, largeur demandée ou 0 pour l'original, ce que l'on voit, auteur, licence)
IMAGES = {
    'septembre': ('Fasti annales, calendario numano, pannello maggiore dei Fasti Antiates, 84-55 a.C. Palazzo Massimo alle Terme -FG1.jpg', 960, 'Un vrai calendrier romain, d’avant Jules César, à Rome', 'Fabrizio Garrisi', 'CC0'),
    'soixante': ('YBC-7289-OBV-labeled.jpg', 960, 'Une tablette de Babylone, avec des nombres écrits par soixante. Les chiffres noirs ont été ajoutés sur la photo', 'A. Urcia, Yale Peabody Museum, annotée par T. L. Franklin', 'CC0'),
    'fevrier': ('Statue-Augustus.jpg', 500, 'L’empereur Auguste. Il n’a pas volé de jour à février !', 'Till Niermann', 'domaine public'),
    'bissextile': ('Retrato de Julio César (26724093101).jpg', 500, 'Un portrait de Jules César, à Turin', 'Ángel M. Felicísimo', 'domaine public'),
    'sandwich': ('John Montagu, 4th Earl of Sandwich.jpg', 500, 'Le vrai comte de Sandwich', 'Thomas Gainsborough', 'domaine public'),
    'chocolat': ('Mujer vertiendo chocolate - Codex Tudela.jpg', 0, 'Une femme verse le chocolat de haut, dans un livre du Mexique, vers 1553', 'auteur inconnu, Codex Tudela', 'domaine public'),
    'ok': ('Martin Van Buren.jpg', 500, 'Martin Van Buren, « Old Kinderhook »', 'Mathew Brady et Levin Handy', 'domaine public'),
    'chiffres': ('Codex Vigilanus Primeros Numeros Arabigos.jpg', 0, 'Nos chiffres, de 9 à 1, dans un livre écrit en Espagne en 976', 'Codex Vigilanus', 'domaine public'),
    'egal': ('First Equation Ever.png', 0, 'Le premier signe égal imprimé, en 1557 : regarde comme il est long !', 'Robert Recorde', 'domaine public'),
    'notes': ('Guido van Arezzo.jpg', 0, 'Le moine Guido, dans un livre du Moyen Âge', 'auteur inconnu', 'domaine public'),
    'robot': ('Capek play.jpg', 0, 'Trois robots, sur la scène, dans la pièce de Karel Čapek', 'auteur inconnu', 'domaine public'),
    'clavier': ('Sholes typewriter.jpg', 500, 'Une des premières machines à écrire de Sholes', 'George Iles', 'domaine public'),
    'piano': ('Grand Piano MET DP300906.jpg', 960, 'Les petits marteaux d’un vrai piano de Cristofori, de 1720 : le plus vieux piano conservé au monde. Il est à New York', 'Metropolitan Museum of Art', 'CC0'),      # prise chez le musée : images.metmuseum.org/CRDImages/mi/original/DP300906.jpg
    'hippopotame': ("Dürer's Rhinoceros, 1515.jpg", 500, 'Le rhinocéros de Dürer, en 1515. Il ne l’avait jamais vu !', 'Albrecht Dürer', 'domaine public'),
    'girafe': ('Girafe donnée au roi de France par le Pacha.JPG', 500, 'La girafe donnée au roi de France en 1827, sur une image imprimée à Lille', 'Blocquel et Castiaux, photo Azurfrog', 'CC BY-SA 4.0'),
    'ecole': ('"The School of Athens" by Raffaello Sanzio da Urbino.jpg', 960, 'L’École d’Athènes. Raphaël a peint les savants grecs en train de discuter, vers 1510', 'Raphaël', 'domaine public'),
    'planete': ('Uranus2.jpg', 500, 'La vraie Uranus, vue de près par la sonde Voyager 2, en 1986', 'NASA/JPL-Caltech', 'domaine public'),
    'vaccin': ('The cow pock.jpg', 960, 'En 1802, un dessinateur se moque du vaccin : il fait pousser des vaches sur les gens ! Ce n’était qu’une peur', 'James Gillray', 'domaine public'),
    'algebre': ('Image-Al-Kitāb al-muḫtaṣar fī ḥisāb al-ğabr wa-l-muqābala.jpg', 0, 'La première page du livre d’al-Khwârizmî, dans une copie faite à la main', 'Copiste inconnu', 'domaine public'),
    'kayak': ('Edward Augustus Inglefield photograph of Inuit man with kayak 1854.jpg', 0, 'Un Inuit et son kayak, photographiés en 1854', 'Edward Augustus Inglefield', 'domaine public'),
    'ketchup': ('Blue Label Ketchup, 1898.jpg', 0, 'Une réclame pour du ketchup, dans un journal de New York, en 1898', 'auteur inconnu', 'domaine public'),
    'karate': ('Karate ShuriCastle.jpg', 960, 'Des élèves de karaté devant le château de Shuri, à Okinawa, en 1938', 'Nakasone Genwa', 'domaine public'),
    'judo': ('Jigoro Kano and Kyuzo Mifune (restoration).jpg', 500, 'Jigoro Kano et son élève Kyuzo Mifune, avant 1938', 'photographe inconnu, photo nettoyée par Jdcollins13', 'domaine public'),
}
UA = {'User-Agent': 'JeuxEducatifsStatic/1.0 (non-commercial educational site)'}


def adresse(nom, large):
    n = nom.replace(' ', '_'); h = hashlib.md5(n.encode()).hexdigest(); q = urllib.parse.quote(n, safe="(),!-_.~'")
    b = 'https://upload.wikimedia.org/wikipedia/commons/'; d = h[0] + '/' + h[:2] + '/' + q
    return b + 'thumb/' + d + '/' + str(large) + 'px-' + q if large else b + d


def prendre(u):
    for k in range(4):
        try:
            return urllib.request.urlopen(urllib.request.Request(u, headers=UA), timeout=60).read()
        except urllib.error.HTTPError as e:
            if e.code not in (429, 503): raise
            a = e.headers.get('Retry-After'); print('  patience', e.code, a, flush=True); time.sleep(max(45, int(a) if a and a.isdigit() else 60))
    raise OSError('trop de refus, relancer plus tard')


def main(seulement_signer=False):
    from PIL import Image
    os.makedirs(ICI + '/vraies', exist_ok=True); lignes = []
    for i, (nom, large, quoi, par, lic) in IMAGES.items():
        f = ICI + '/vraies/' + i + '.webp'
        if not os.path.exists(f):
            if seulement_signer: continue
            try:
                o = prendre(adresse(nom, large))
            except Exception as e:      # refusée : on passe à la suivante, une autre fois peut-être
                print('✗', i, e, flush=True); time.sleep(15); continue
            with tempfile.TemporaryDirectory() as t:
                open(t + '/a', 'wb').write(o); im = Image.open(t + '/a').convert('RGB'); im.thumbnail((960, 960)); im.save(f, 'WEBP', quality=80, method=6)
            print('✓', i, os.path.getsize(f), flush=True); time.sleep(15)
        t = Image.open(f).size; page = 'https://commons.wikimedia.org/wiki/File:' + urllib.parse.quote(nom.replace(' ', '_'), safe='(),!-_.~')
        lignes.append('    %s: { quoi: %s, par: %s, lic: %s, page: %s, t: [%d, %d] }' % (i, *[json.dumps(x, ensure_ascii=False) for x in (quoi, par, lic, page)], *t))
    s = open(ICI + '/vraies.js', encoding='utf-8').read(); a = s.index('  var V = {'); b = s.index('  };', a)
    open(ICI + '/vraies.js', 'w', encoding='utf-8').write(s[:a] + '  var V = {\n' + ',\n'.join(lignes) + '\n' + s[b:])


main('--signer' in sys.argv)
