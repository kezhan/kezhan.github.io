#!/usr/bin/env python3
"""Grave les partitions : outils/chansons/<nom>.py -> ../<nom>.html (10 niveaux, paroles en 6 langues).

  pip install lilypond                      # la version 2.25.12, une fois
  python3 graver.py frere_jacques           # une chanson (ou plusieurs)
  python3 graver.py --verifier frere_jacques    # contrôle sans graver : mesures, syllabes, étendue des mains
  python3 graver.py --serrer                # range serrées les pages déjà gravées, sans regraver
  python3 graver.py --tout                  # toutes, et le sommaire index.html

Le format d'une chanson est décrit dans LISEZMOI.md."""
import base64, glob, gzip, html, json, os, re, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor
from fractions import Fraction as F

ICI = os.path.dirname(os.path.abspath(__file__))
SITE = os.path.dirname(ICI)
LANGUES = [('fr', 'Français'), ('en', 'English'), ('it', 'Italiano'), ('lb', 'Lëtzebuergesch'), ('de', 'Deutsch'), ('zh', '中文')]
NIVEAUX = ['Premières notes', 'Une main, avec le nom des notes', 'Une main', 'Deux mains', 'Deux notes à gauche', 'Des accords', 'Boum-tchac', 'La main gauche roule', 'Grands arpèges', 'Concert']
NOTES = {'c': 0, 'd': 2, 'e': 4, 'f': 5, 'g': 7, 'a': 9, 'b': 11}
NOMS = {'c': 'do', 'd': 'ré', 'e': 'mi', 'f': 'fa', 'g': 'sol', 'a': 'la', 'b': 'si'}
COULEURS = {'c': (.85, .10, .10), 'd': (.93, .45, 0), 'e': (.75, .60, 0), 'f': (.10, .58, .20), 'g': (.05, .55, .80), 'a': (.20, .25, .75), 'b': (.58, .20, .70)}
ACCORDS = {'': (0, 4, 7), 'm': (0, 3, 7), '7': (0, 4, 7, 10), 'm7': (0, 3, 7, 10), 'maj7': (0, 4, 7, 11), 'dim': (0, 3, 6), 'dim7': (0, 3, 6, 9), 'sus4': (0, 5, 7), '6': (0, 4, 7, 9), 'aug': (0, 4, 8)}


class Faute(Exception):
    pass


def version():
    return os.environ.get('VERSION') or 'n11'


# ---------------------------------------------------------------- lire la notation (un petit morceau de LilyPond, hauteurs absolues)
HAUTEUR = r"[a-g](?:isis|eses|is|es|s)?[',]*"
JETON = re.compile(r"\s*(?:(\|)|(\\tuplet\s+\d+/\d+\s*\{)|(\})|(\\clef\s+\w+|\\ottava\s+#-?\d)|(<\s*%s(?:\s+%s)*\s*>|%s|r)(\d+\.*)?(~)?((?:-[1-5]\b|-[.>_^!-]|\\[a-zA-Z]+|\\[<>!]|\(|\)|\[|\])*))" % (HAUTEUR, HAUTEUR, HAUTEUR))


def midi(h):
    m = re.match(r"([a-g])(isis|eses|is|es|s)?([',]*)", h)
    return 48 + NOTES[m[1]] + {'isis': 2, 'eses': -2, 'is': 1, 'es': -1, 's': -1, None: 0}[m[2]] + 12 * (m[3].count("'") - m[3].count(','))


def valeur(d):
    return F(4, int(d.rstrip('.'))) * (2 - F(1, 2 ** d.count('.')))


def lire(texte, mesure, levee, ou):
    """-> (jetons, durée totale). Un jeton joué : dict(t, d, hauteurs, ecrit, lie, suite). Chaque « | » doit tomber juste."""
    pos, i, dur, facteur, sortie = F(0), 0, '4', F(1), []
    texte = texte.strip()
    while i < len(texte):
        m = JETON.match(texte, i)
        if not m or m.end() == i:
            raise Faute('%s : je ne comprends pas « %s »' % (ou, texte[i:i + 30]))
        i = m.end()
        while i < len(texte) and texte[i].isspace():
            i += 1
        if m[1]:
            if (pos - levee) % mesure:
                raise Faute('%s : la mesure qui finit au temps %s ne tombe pas juste (…%s|)' % (ou, float(pos), texte[max(0, m.start() - 45):m.start()]))
            sortie.append({'brut': '|\n'})
        elif m[2]:
            a, b = re.findall(r'\d+', m[2]); facteur = F(int(b), int(a)); sortie.append({'brut': m[2]})
        elif m[3]:
            facteur = F(1); sortie.append({'brut': '}'})
        elif m[4]:
            sortie.append({'brut': m[4]})
        else:
            dur = m[6] or dur
            hs = [] if m[5] == 'r' else re.findall(HAUTEUR, m[5])
            d = valeur(dur) * facteur
            sortie.append({'t': pos, 'd': d, 'h': hs, 'v': dur, 'lie': bool(m[7]), 'suite': m[8] or ''})
            pos += d
    if (pos - levee) % mesure:
        raise Faute('%s : la dernière mesure est incomplète (%s noires en tout)' % (ou, float(pos)))
    return sortie, pos


def jouees(jetons):
    """les notes qui se jouent, sans les liaisons de prolongation"""
    out, ouvertes = [], {}
    for j in jetons:
        if 't' not in j:
            continue
        neuves = {}
        j['n'] = []
        for h in j['h']:
            m = midi(h)
            if m in ouvertes and ouvertes[m]['fin'] == j['t']:
                e = ouvertes[m]; e['fin'] += j['d']
            else:
                e = {'t': j['t'], 'm': m, 'fin': j['t'] + j['d'], 'h': h}
                out.append(e)
            j['n'].append(e)
            if j['lie']:
                neuves[m] = e
        ouvertes = neuves
    return out


def lire_accords(texte, mesure, levee):
    out, t = [], F(0)
    for mes in texte.split('|'):
        for x in mes.split():
            m = re.match(r'(?:N|([A-G])([b#]?)(maj7|m7|dim7|dim|sus4|aug|m|7|6)?(?:/([A-G])([b#]?))?)\*([\d.]+)$', x)
            if not m:
                raise Faute('accords : je ne comprends pas « %s »' % x)
            d = F(m[6]).limit_denominator(8)
            if m[1]:
                pc = lambda a, b: (NOTES[a.lower()] + (b == '#') - (b == 'b')) % 12
                r = pc(m[1], m[2])
                out.append({'t': t, 'd': d, 'r': r, 'b': pc(m[4], m[5]) if m[4] else r, 'c': [(r + i) % 12 for i in ACCORDS[m[3] or '']], 'nom': x})
            t += d
        if mes.split() and (t - levee) % mesure:
            raise Faute('accords : la mesure « %s » ne tombe pas juste' % mes.strip())
    return out, t


# ---------------------------------------------------------------- les accompagnements automatiques, du plus simple au plus riche
DIESES = ['c', 'cis', 'd', 'dis', 'e', 'f', 'fis', 'g', 'gis', 'a', 'ais', 'b']
BEMOLS = ['c', 'des', 'd', 'ees', 'e', 'f', 'ges', 'g', 'aes', 'a', 'bes', 'b']


def ecrire(m, accord=None):
    noms = BEMOLS if accord and re.match(r'(.b|F|Gm|Cm|Dm|C7)', accord['nom']) else DIESES
    o = m // 12 - 4
    return noms[m % 12] + ("'" * o if o > 0 else ',' * -o)


VALEURS = {F(4, b) * (2 - F(1, 2 ** p)): str(b) + '.' * p for b in (1, 2, 4, 8, 16) for p in (0, 1)}


def couper(d):
    out = []
    while d > 0:
        x = max(v for v in VALEURS if v <= d); out.append(x); d -= x
    return out


def tenir(hs, d):
    ds = couper(d)
    corps = 'r' if not hs else hs[0] if len(hs) == 1 else '<' + ' '.join(hs) + '>'
    return ' '.join(corps + VALEURS[x] + ('~' if hs and k < len(ds) - 1 else '') for k, x in enumerate(ds))


def dans(pc, bas):
    """la hauteur de cette classe, à partir de bas"""
    return bas + (pc - bas) % 12


def main_gauche(style, acc, S):
    mes, lev, mel, total = S['mesure'], S['levee'], S['chant'], S['total']
    ternaire = S['ternaire']
    coup = F(3, 2) if ternaire else F(1)
    fin, sortie, avant = F(0), [], [48, 52, 55]

    def plafond(a):
        l = [e['m'] for e in mel if e['t'] < a['t'] + a['d'] and e['fin'] > a['t']]
        return min(l) if l else 72

    def barre():
        if (fin - lev) % mes == 0 and fin < total:
            sortie.append('|')
    if acc and acc[0]['t'] > 0:
        fin = acc[0]['t']; sortie.append(tenir([], fin)); barre()
    for a in acc:
        if a['t'] > fin:
            sortie.append(tenir([], a['t'] - fin)); fin = a['t']; barre()
        haut, d = plafond(a), a['d']
        b = dans(a['b'], 48)
        while b >= haut - 2 and b > 36:
            b -= 12
        quinte = next((x for x in a['c'] if (x - a['r']) % 12 in (6, 7, 8)), a['c'][-1])
        grave = dans(a['b'], 36)   # de do grave à si
        n = lambda *l: [ecrire(x, a) for x in sorted(set(l))]
        # l'accord serré, au plus près du précédent
        trois = a['c'] if len(a['c']) == 3 else [a['c'][0], a['c'][1], a['c'][3]]
        choix = []
        for bas in range(40, 58):
            if bas % 12 in trois:
                v = sorted(dans(x, bas) for x in trois)
                if v[-1] < haut:
                    choix.append((sum(abs(x - y) for x, y in zip(v, avant)) + max(0, 45 - v[0]) * 2, v))
        serre = min(choix)[1] if choix else sorted(dans(x, 40) for x in trois)
        avant = serre
        if style == 'tenue':
            jeu = [(d, n(b))]
        elif style == 'quinte':
            q = dans(quinte, b + 1)
            jeu = [(d, n(b, q) if q < haut else n(b - 12, q - 12) if b - 12 >= 36 else n(b))]
        elif style == 'accords':
            pas = {F(4): F(2), F(3): F(3, 2) if ternaire else F(3)}.get(mes, mes); jeu = []
            reste = d
            while reste > 0:
                jeu.append((min(pas, reste), n(*serre))); reste -= pas
        elif style == 'boum':
            jeu, reste, k = [], d, 0
            basse2 = dans(quinte, 36) if quinte != a['b'] else grave
            if ternaire:
                while reste >= F(3, 2):
                    jeu += [(F(1), n(grave if k % 2 == 0 else basse2)), (F(1, 2), n(*serre))]; reste -= F(3, 2); k += 1
            elif mes == 3:
                while reste >= 1:
                    jeu.append((F(1), n(grave) if k % 3 == 0 else n(*serre))); reste -= 1; k += 1
            else:
                while reste >= 1:
                    jeu.append((F(1), n(grave if k % 4 == 0 else basse2) if k % 2 == 0 else n(*serre))); reste -= 1; k += 1
            if reste > 0:
                jeu.append((reste, n(grave) if not jeu else n(*serre)))
        else:
            if style == 'roule':
                g, m_, h_ = serre
                motif, pas = ([g, m_, h_] if ternaire else [g, h_, m_, h_, m_, h_] if mes == 3 else [g, h_, m_, h_]), F(1, 2)
            else:
                q, o = dans(quinte, grave + 1), grave + 12
                t3 = dans(a['c'][1], o + 1)
                motif = [grave, q, o, t3, o, q] if ternaire or mes == 3 else [grave, q, o, t3, dans(quinte, t3 + 1), t3, o, q]
                pas = F(1, 2) if style == 'arpege' else F(1, 4)
                if style == 'torrent' and mes == 3 and not ternaire:
                    motif = [grave, q, o, t3, dans(quinte, t3 + 1), o + 12, dans(quinte, t3 + 1), t3, o, q, o, q]
            jeu = [(min(pas, d - k * pas), n(motif[k % len(motif)])) for k in range(int(-(-d // pas)))]
        for x, hs in jeu:
            sortie.append(tenir(hs, x)); fin += x
        barre()
    if fin < total:
        sortie.append(tenir([], total - fin))
    return ' '.join(sortie)


def main_droite(style, S, prises=()):
    """la mélodie enrichie de notes de l'accord : 'tierces' (niveau 9) ou 'octaves' (niveau 10)"""
    bas = min(e['m'] for e in S['chant'])
    monte = 12 if style == 'octaves' or bas < 60 else 0
    out = []
    for j in S['jetons']:
        if 'brut' in j:
            out.append(j['brut']); continue
        if not j['h']:
            out.append('r' + j['v']); continue
        m, h = midi(j['h'][0]) + monte, j['h'][0]
        a = next((x for x in S['accords'] if x['t'] <= j['t'] < x['t'] + x['d']), None)
        temps = (j['t'] - S['levee']) % (F(3, 2) if S['ternaire'] else 1) == 0
        l = [m]
        if a and temps and j['d'] >= 1:
            sous = [x for x in range(m - 9, m - 2) if x % 12 in a['c']]
            if style == 'octaves':
                l = [m - 12] + ([sous[-1]] if sous and j['d'] >= 1 else []) + [m]
            elif sous:
                l = [sous[-1], m]
        elif style == 'octaves' and j['d'] >= 1:
            l = [m - 12, m]
        l = [x for x in l[:-1] if (j['t'], x) not in prises] + [m]   # la main gauche y est déjà
        haut = h + "'" * (monte // 12) if ',' not in h else ecrire(m)
        hs = [ecrire(x, a) for x in l[:-1]] + [haut]
        out.append((hs[0] if len(hs) == 1 else '<' + ' '.join(hs) + '>') + j['v'] + ('~' if j['lie'] else ''))
    return ' '.join(out)


# ---------------------------------------------------------------- les couplets, déroulés l'un après l'autre
def coupe(jetons, t):
    """l'endroit où couper au temps t (rang du jeton), ou None si une note ou un triolet passe par-dessus"""
    i = next((i for i, j in enumerate(jetons) if 't' in j and j['t'] >= t), len(jetons))
    if i < len(jetons) and jetons[i]['t'] != t:
        return None
    avant = [j for j in jetons[:i] if 't' in j]
    if avant and avant[-1]['t'] + avant[-1]['d'] != t:
        return None
    k = i
    while k and 't' not in jetons[k - 1] and jetons[k - 1]['brut'].strip() not in ('|', '}'):
        k -= 1   # clef, octave, début de triolet : ils vont avec la suite
    ouverts = sum(('{' in j['brut']) - (j['brut'].strip() == '}') for j in jetons[:k] if 'brut' in j)
    return None if ouverts else k


def etat(jetons, clef):
    """la clef et l'octave en vigueur à la fin de ces jetons"""
    oct_ = '\\ottava #0'
    for j in jetons:
        b = j.get('brut', '')
        if '\\clef' in b: clef = b.strip()
        if '\\ottava' in b: oct_ = b.strip()
    return clef, oct_


def derouler(n, autre, nb, S):
    """la chanson entière : l'introduction, puis les nb couplets, puis la fin. `autre` : le niveau d'où viennent les couplets du milieu"""
    mes, lev, total = S['mesure'], S['levee'], S['total']
    mains = ['jd', 'jg'] if n.get('jg') else ['jd']
    source = [autre if autre and i % 2 and i < nb - 1 else n for i in range(nb)]

    def bornes(x, m, fin):
        a, b = coupe(x[m], x['intro']), coupe(x[m], x['intro'] + fin)
        if a is None or b is None:
            raise Faute('niveau %d : une note passe par-dessus le début ou la fin du chant, impossible d\'y enchaîner les couplets' % x['k'])
        return a, b
    chante = max(e['fin'] for e in S['chant'])
    sorties, debuts, t = {m: list(n[m][:bornes(n, m, total)[0]]) for m in mains}, [], n['intro']
    for i, x in enumerate(source):
        fin, repos = total, F(0)
        if lev and i < nb - 1:   # la levée du couplet suivant prend la place du dernier silence, sinon on ajoute une mesure
            if chante <= total - lev and all(coupe(x[m], x['intro'] + total - lev) is not None for m in mains):
                fin = total - lev
            else:
                repos = mes - lev
        debuts.append(t)
        for m in mains:
            a, b = bornes(x, m, fin)
            clef = '\\clef treble' if m == 'jd' else '\\clef bass'
            avant, apres = etat(sorties[m], clef), etat(x[m][:a], clef)
            sorties[m] += [{'brut': z} for y, z in zip(avant, apres) if y != z]
            if m == 'jd':
                sorties[m].append({'brut': '\\mark \\markup \\circle \\bold "%d"' % (i + 1)})
            bout = [dict(j, t=j['t'] - x['intro'] + t) if 't' in j else j for j in x[m][a:b]]
            if i < nb - 1:
                dernier = next((j for j in reversed(bout) if 't' in j), None)
                if dernier: dernier['lie'] = False
            sorties[m] += bout
            z = t + fin
            for d in couper(repos):
                sorties[m].append({'t': z, 'd': d, 'h': [], 'v': VALEURS[d], 'lie': False, 'suite': ''}); z += d
        t += fin + repos
    plus = t - n['intro'] - total
    for m in mains:
        a, b = bornes(n, m, total)
        n['_' + m] = sorties[m] + [dict(j, t=j['t'] + plus) if 't' in j else j for j in n[m][b:]]
    n['debuts'] = debuts
    return plus


# ---------------------------------------------------------------- une chanson
def syllabes(texte):
    return [x for x in texte.replace('|', ' ').split()]


def charger(nom):
    esp = {}
    exec(open(os.path.join(ICI, 'chansons', nom + '.py'), encoding='utf-8').read(), esp)
    return esp['CHANSON']


def preparer(nom):
    """-> la chanson et ses dix niveaux, tout contrôlé ; les fautes sont levées, les remarques rendues"""
    c, dit = charger(nom), []
    a, b = map(int, c['mesure'].split('/'))
    mes = F(4 * a, b); lev = F(c.get('levee', 0)).limit_denominator(16) % mes
    base = {'mesure': mes, 'levee': lev, 'ternaire': b == 8 and a % 3 == 0}
    jet, total = lire(c['melodie'], mes, lev, 'melodie')
    chant = jouees(jet)
    acc, ta = lire_accords(c['accords'], mes, lev)
    if ta != total:
        raise Faute('accords : %s noires, la mélodie en a %s' % (float(ta), float(total)))
    S = dict(base, jetons=jet, chant=chant, total=total, accords=acc)
    cinq, tc = lire(c['cinq_doigts'], mes, lev, 'cinq_doigts')
    cinqn = jouees(cinq)
    if [(e['t'], e['fin']) for e in cinqn] != [(e['t'], e['fin']) for e in chant] and [e['t'] for e in cinqn] != [e['t'] for e in chant]:
        raise Faute('cinq_doigts : le rythme doit être celui de la mélodie')
    def lire_paroles(source, ou):
      paroles = {}
      for l, _ in LANGUES:
        t = source.get(l)
        if not t:
            dit.append('%s : il manque %s' % (ou, l)); continue
        s = syllabes(t)
        if len(s) != len(chant):
            lignes, k = [], 0
            for li in t.strip().split('\n'):
                z = len(syllabes(li)); lignes.append('    notes %d à %d : %s' % (k + 1, k + z, li.strip())); k += z
            raise Faute('%s %s : %d syllabes pour %d notes\n%s' % (ou, l, len(s), len(chant), '\n'.join(lignes)))
        paroles[l] = s
      return paroles
    paroles = lire_paroles(c['paroles'], 'paroles')
    strophes = [paroles] + [lire_paroles(x, 'couplet %d' % i) for i, x in enumerate(c.get('couplets', []), 2)]
    if len(strophes) == 1:
        dit.append('couplets : un seul couplet (normal si la chanson n\'en a pas d\'autre)')
    doigts = c.get('doigts', '').split()
    if doigts and len(doigts) != len(chant):
        raise Faute('doigts : %d pour %d notes' % (len(doigts), len(chant)))

    # niveau 1 : le début seulement, jusqu'à la fin de sa mesure
    k = min(c['debut'], len(chant)); t1 = chant[k]['t'] if k < len(chant) else total
    un, pos = [], F(0)
    for j in cinq:
        if 't' in j and j['t'] >= t1:
            break
        un.append(j); pos = j['t'] + j['d'] if 't' in j else pos
    while un and 'brut' in un[-1]:
        un.pop()
    reste = (lev - pos) % mes
    texte1 = ' '.join(j['brut'] if 'brut' in j else (('r' if not j['h'] else j['h'][0]) + j['v'] + ('~' if j['lie'] else '')) for j in un) + (' ' + tenir([], reste) if reste else '')

    # niveaux 1 et 2 : la main ne bouge pas, chaque note a son doigt (ou `doigts_cinq` dans la chanson, si la main doit bouger)
    doigts5 = c.get('doigts_cinq', '').split()
    if doigts5 and len(doigts5) != len(cinqn):
        raise Faute('doigts_cinq : %d pour %d notes' % (len(doigts5), len(cinqn)))
    if not doigts5:
        degre = lambda e: 'cdefgab'.index(e['h'][0]) + 7 * (e['m'] // 12)
        ds = [degre(e) for e in cinqn]
        k = 1
        while k < len(ds) and max(ds[:k + 1]) - min(ds[:k + 1]) <= 4:
            k += 1
        bas = min(ds[:k])   # la main se pose sur le début ; si une note sort plus loin, elle se déplace juste assez
        for d in ds:
            bas = d if d < bas else d - 4 if d > bas + 4 else bas
            doigts5.append(str(d - bas + 1))
    base_tempo = c['tempo']
    auto = {
        1: dict(md=texte1, tempo=round(base_tempo * .7), noms=True, doigts=doigts5),
        2: dict(md=c['cinq_doigts'], tempo=round(base_tempo * .8), noms=True, doigts=doigts5),
        3: dict(md=c['melodie'], tempo=round(base_tempo * .9), doigts=doigts),
        4: dict(md=c['melodie'], mg='tenue', tempo=round(base_tempo * .9), doigts=doigts),
        5: dict(md=c['melodie'], mg='quinte', doigts=doigts),
        6: dict(md=c['melodie'], mg='accords', doigts=doigts),
        7: dict(md=c['melodie'], mg='boum'),
        8: dict(md=c['melodie'], mg='roule', pedale=True),
        9: dict(md='tierces', mg='arpege', pedale=True),
        10: dict(md='octaves', mg='torrent', pedale=True),
    }
    niveaux = []
    for k in range(1, 11):
        n = dict(auto[k]); main = c.get('niveaux', {}).get(k, {})
        n.update(main)
        if 'md' in main or 'melodie' in main:
            n['doigts'] = main.get('doigts', [])
        if n.get('mg') and re.match(r'[a-z]+$', n['mg']):
            n['mg'] = main_gauche(n['mg'], acc, S)
        if n['md'] in ('tierces', 'octaves'):
            prises = {(e['t'], e['m']) for e in jouees(lire(n['mg'], mes, lev, 'main gauche')[0])} if n.get('mg') else ()
            n['md'] = main_droite(n['md'], S, prises)
        ou = 'niveau %d, main %s'
        n['k'] = k; n.setdefault('tempo', base_tempo); intro = F(n.get('intro', 0)).limit_denominator(16)
        if intro % mes:
            raise Faute('niveau %d : intro=%s, il faut des mesures entières' % (k, float(intro)))
        n['jd'], td = lire(n['md'], mes, lev, ou % (k, 'droite'))
        mains = [n['jd']]
        if n.get('mg'):
            n['jg'], tg = lire(n['mg'], mes, lev, ou % (k, 'gauche'))
            if tg != td:
                raise Faute('niveau %d : la main droite a %s noires, la gauche %s' % (k, float(td), float(tg)))
            mains.append(n['jg'])
        for l, ds in zip(mains, (n.get('doigts'), n.get('doigts_mg'))):   # chaque doigt sur sa note, avant de dérouler
            jouees(l); vus, ds = set(), iter(ds.split() if isinstance(ds, str) else ds or [])
            for j in l:
                if j.get('h') and id(j['n'][0]) not in vus:
                    j['doigt'] = next(ds, '.'); vus.add(id(j['n'][0]))
        n['total'], n['intro'], n['debuts'] = td, intro, [intro]
        if k >= 8 and len(strophes) > 1:
            autre = niveaux[9 - 1] if k == 10 else None
            if autre and autre.get('tonalite') != n.get('tonalite'):
                autre = None
            td += derouler(n, autre, len(strophes), S)
            mains = [n['_jd']] + ([n['_jg']] if n.get('jg') else [])
        notes = []
        for x, l in enumerate(mains):
            for e in jouees(l):
                e['main'] = x; notes.append(e)
            for j in l:
                if j.get('h'):
                    hs = sorted(midi(h) for h in j['h'])
                    if hs[-1] - hs[0] > (12 if k < 9 else 14):
                        dit.append('niveau %d, temps %s : un accord trop large pour une main (%s)' % (k, float(j['t']), ' '.join(j['h'])))
                    if hs[0] < 21 or hs[-1] > 108:
                        raise Faute('niveau %d : %s est hors du clavier' % (k, ' '.join(j['h'])))
        notes.sort(key=lambda e: (e['t'], e['main'], e['m']))
        for i, e in enumerate(notes):
            e['i'] = i
        # une même touche demandée par les deux mains au même moment
        vus = {}
        for e in notes:
            if (e['t'], e['m']) in vus:
                dit.append('niveau %d, temps %s : %s est joué par les deux mains à la fois' % (k, float(e['t']), e['h']))
            vus[e['t'], e['m']] = 1
        n['notes'], n['total'] = notes, td
        n['ecrit'] = mains
        # le chant doit s'entendre : chaque note de la mélodie se retrouve à son moment, à l'octave près
        if k >= 3 and not n.get('libre'):
            ici = {}
            for e in notes:
                ici.setdefault(e['t'], set()).add(e['m'] % 12)
            perdues = [e for e in chant if e['m'] % 12 not in ici.get(e['t'] + intro, ())]
            if perdues:
                dit.append('niveau %d : %d notes du chant ne se retrouvent pas à leur place (la première au temps %s : %s). Voulu ? alors libre=True' % (k, len(perdues), float(perdues[0]['t'] + intro), perdues[0]['h']))
        if td < total + intro and k > 1:
            raise Faute('niveau %d : plus court que la chanson' % k)
        niveaux.append(n)
    S.update(c=c, nom=nom, paroles=paroles, strophes=strophes, niveaux=niveaux, a=a, b=b)
    return S, dit


# ---------------------------------------------------------------- vers LilyPond
def ly_main(jetons, k):
    out, vus = [], set()
    for j in jetons:
        if 'brut' in j:
            out.append(j['brut']); continue
        if not j['h']:
            out.append('r' + j['v'] + j['suite']); continue
        tetes = []
        for h, e in zip(j['h'], j['n']):
            r, v, b = COULEURS[h[0]]
            tetes.append("\\tweak output-attributes #'((class . \"tete\") (data-c . \"%d\") (data-n . \"%d\")) \\tweak color #(rgb-color %s %s %s) %s" % (k - 1, e['i'], r, v, b, h))
        d = ''
        if j['n'][0]['i'] not in vus and j.get('doigt', '.') in '12345':
            d = '^' + j['doigt']
        vus.add(j['n'][0]['i'])
        out.append('<' + ' '.join(tetes) + '>' + j['v'] + d + j['suite'] + ('~' if j['lie'] else ''))
    return ' '.join(out)


def ly_paroles(S, n):
    if n.get('paroles') is False:
        return ''
    t, out, k = F(0), [], n['k']
    chant = S['chant'][:S['c']['debut']] if k == 1 else S['chant']

    def vers(x):
        nonlocal t
        if x > t:
            out.append('\\skip 1*%s' % ((x - t) / 4)); t = x
    for debut, strophe in zip(n['debuts'], S['strophes']):
        for i, e in enumerate(chant):
            mots = [(z, strophe[l][i]) for z, (l, _) in enumerate(LANGUES) if l in strophe and strophe[l][i] != '_']
            if not mots:
                continue
            vers(e['t'] + debut)
            suiv = chant[i + 1]['t'] if i + 1 < len(chant) else e['fin']
            out.append('\\markup \\overlay { %s }1*%s' % (' '.join('\\with-color #(rgb-color 0.00%d 0 0) \\center-align "%s"' % (z + 1, m.replace('~', '\u00a0').replace('"', '\\"')) for z, m in mots), (suiv - e['t']) / 4))
            t += suiv - e['t']
    return ' '.join(out)


def ly_noms(S, n):
    t, out = F(0), []
    for j in n['jd']:
        if 't' not in j:
            continue
        if j['h'] and not (j['n'][0]['t'] < j['t']):
            h, e = j['h'][0], j['n'][0]
            r, v, b = COULEURS[h[0]]
            out.append("\\once \\override LyricText.output-attributes = #'((class . \"nom\") (data-c . \"%d\") (data-n . \"%d\")) \\once \\override LyricText.color = #(rgb-color %s %s %s) \"%s\"1*%s" % (n['k'] - 1, e['i'], r, v, b, NOMS[h[0]] + ('♯' if 'is' in h else '♭' if re.match(r"[a-g]e?s", h) else ''), j['d'] / 4))
        else:
            out.append('\\skip 1*%s' % (j['d'] / 4))
    return ' '.join(out)


def partition(S, n):
    c, k = S['c'], n['k']
    large = {8: 118, 9: 122, 10: 126}.get(k, 100)
    tete = '\\time %d/%d' % (S['a'], S['b']) + (' \\partial 1*%s' % (S['levee'] / 4) if S['levee'] else '')
    ton = '\\key %s' % n.get('tonalite', c.get('tonalite', 'c \\major'))
    gros = "\\with { \\override Fingering.font-size = #-1 \\override Fingering.padding = #0.5 } " if n.get('noms') else ''   # les débutants lisent d'abord le doigt
    droite = '\\new Staff %s{ \\clef treble %s %s %s \\bar "|." }' % (gros, ton, tete, ly_main(n['ecrit'][0], k))
    noms = '\\new Lyrics \\with { \\override LyricText.font-size = #3.4 \\override LyricText.font-series = #\'bold } \\lyricmode { %s }' % ly_noms(S, n) if n.get('noms') else ''
    par = '\\new Lyrics \\with { \\override LyricText.font-size = #1.2 \\override LyricText.self-alignment-X = #0 \\override VerticalAxisGroup.nonstaff-relatedstaff-spacing.padding = #0.7 } \\lyricmode { %s }' % ly_paroles(S, n)
    if n.get('mg'):
        g = '\\new Staff { \\clef bass %s %s %s \\bar "|." }' % (ton, tete, ly_main(n['ecrit'][1], k))
        corps = '\\new PianoStaff << %s %s %s >>' % (droite, par, g)
    else:
        corps = '<< %s %s %s >>' % (droite, noms, par)
    return r'''\version "2.25.12"
#(set-global-staff-size 20)
#(ly:set-option 'point-and-click #f)
\paper { indent = 0 print-page-number = ##f tagline = ##f oddHeaderMarkup = ##f evenHeaderMarkup = ##f
  paper-width = %.1f\mm paper-height = %.1f\mm left-margin = 5\mm right-margin = 5\mm top-margin = 4\mm bottom-margin = 4\mm
  ragged-last = ##f ragged-bottom = ##t ragged-last-bottom = ##t system-system-spacing.padding = #2.5 }
\score { %s \layout { \context { \Score \omit BarNumber } \context { \Staff \numericTimeSignature } \context { \PianoStaff \consists #Span_stem_engraver } } }
''' % (large * 1.7573, large * 1.7573 * .707, corps)


def lilypond():
    if os.environ.get('LILYPOND'):
        return os.environ['LILYPOND']
    for d in sys.path:
        p = os.path.join(d, 'lilypond-binaries', 'bin', 'lilypond')
        if os.path.exists(p):
            return p
    return 'lilypond'


def graver(ly):
    with tempfile.TemporaryDirectory() as d:
        open(d + '/p.ly', 'w', encoding='utf-8').write(ly)
        r = subprocess.run([lilypond(), '--svg', '-dno-point-and-click', '-o', d + '/p', d + '/p.ly'], capture_output=True, text=True)
        f = [x for x in glob.glob(d + '/p*.svg')]
        if r.returncode or not f:
            raise Faute('LilyPond : ' + r.stderr[-1500:])
        for x in r.stderr.split('\n'):
            if 'warning' in x and 'point-and-click' not in x:
                print('    ', x.strip()[-160:])
        f.sort(key=lambda x: int((re.findall(r'-(\d+)\.svg$', x) or [0])[0]))
        return [open(x, encoding='utf-8').read() for x in f]


def alleger(svg, glyphes, langues):
    """les signes répétés ne sont écrits qu'une fois dans la page ; chaque syllabe porte sa langue"""
    svg = re.sub(r'<style.*?</style>\s*', '', svg, flags=re.S)
    svg = re.sub(r'</?a\b[^>]*>\s*', '', svg)
    svg = re.sub(r'<svg[^>]*(viewBox="[^"]*")[^>]*>', r'<svg xmlns="http://www.w3.org/2000/svg" \1>', svg)

    def langue(m):
        z = int(round(float(m[1]) * 10)) - 1
        return '<g class="par" lang="%s">' % LANGUES[z][0]
    svg = re.sub(r'rgba\(([\d.]+)%, ([\d.]+)%, ([\d.]+)%, 100\.0000%\)', lambda m: 'rgb(%s)' % ', '.join('%g%%' % float(x) for x in m.groups()), svg)
    svg = re.sub(r'<g color="rgb\((0\.\d)%, 0%, 0%\)">', langue, svg)
    svg = re.sub(r'(<g class="tete"[^>]*)>\s*<g color="([^"]*)">(.*?)</g>\s*</g>\s*</g>', r'\1 color="\2">\3</g></g>', svg, flags=re.S)

    def glyphe(m):
        d = re.sub(r'\s+', ' ', m[2])
        i = glyphes.setdefault(d, len(glyphes))
        return '<use href="#s%d" transform="%s"/>' % (i, m[1])
    svg = re.sub(r'<path transform="(scale\([^"]*\))" d="([^"]*)" fill="currentColor"/>', glyphe, svg)
    svg = re.sub(r'<text ([^>]*)>\s*<tspan>\s*(.*?)\s*</tspan>\s*</text>', r'<text \1>\2</text>', svg, flags=re.S)
    svg = svg.replace(' text-anchor="start"', '').replace(' stroke-linejoin="round" stroke-linecap="round"', '').replace(' ry="0.0000"', '')
    svg = re.sub(r'(\d+\.\d\d)\d\d(?=[,)\"])', r'\1', re.sub(r'scale\(0\.00(\d\d), -0\.00\d\d\)', r'scale(.00\1 -.00\1)', svg))
    svg = re.sub(r'<g transform="([^"]*)">\s*(<(?:rect|line|use|text|polygon|path)[^>]*?/>)\s*</g>', lambda m: '<g transform="%s">%s</g>' % m.groups(), svg)
    return re.sub(r'\n\s*', '', svg)


def battue(S, n):
    """le temps battu, en secondes, et combien par mesure"""
    noire = 60 / n['tempo']
    nb, t = (S['a'] // 3, 1.5 * noire) if S['ternaire'] else (S['a'], 4 / S['b'] * noire)
    if t < 0.36 and nb % 2 == 0:
        nb //= 2; t *= 2
    return {'temps': round(t, 4), 'nombre': nb}


PAGES = re.compile(r'(?:<div class="page" data-niveau="\d+" hidden>.*?</svg></div>\n)+', re.S)


def serrer(h):
    """Range les pages gravées en gzip et base64, dix fois plus petites ; gravures.js les déplie à l'identique dans le navigateur."""
    def sac(m):
        b = base64.b64encode(gzip.compress(m[0].encode(), 9, mtime=0)).decode()
        return '<script class="gravures" type="text/plain">%s</script><script src="gravures.js?v=n1"></script>\n' % b
    return PAGES.sub(sac, h, count=1)


def page(S):
    c = S['c']; glyphes, corps, notes = {}, [], []
    with ThreadPoolExecutor() as ex:
        dessins = list(ex.map(lambda n: graver(partition(S, n)), S['niveaux']))
    for n, svgs in zip(S['niveaux'], dessins):
        k, noire = n['k'] - 1, 60 / n['tempo']
        l = []
        for e in n['notes']:
            x = [round(float(e['t']) * noire, 3), round(float(e['fin'] - e['t']) * noire, 3), e['m'], e['main']]
            if n.get('pedale'):   # la pédale : la note sonne jusqu'au prochain accord
                ici = max([d for d in n['debuts'] if d <= e['t']], default=None)
                a = [y for y in S['accords'] if ici is not None and y['t'] + ici <= e['t'] < y['t'] + y['d'] + ici]
                pas = F(2) if S['mesure'] == 4 else S['mesure']   # hors du chant, on change de pédale au moins toutes les deux noires en 4/4
                fin = a[0]['t'] + a[0]['d'] + ici if a else (e['t'] - S['levee']) // pas * pas + pas + S['levee']
                if fin > e['fin']:
                    x.append(round(float(fin - e['t']) * noire, 3))
            l.append(x)
        notes.append(l)
        corps += ['<div class="page" data-niveau="%d" hidden>%s</div>' % (k, alleger(s, glyphes, S['paroles'])) for s in svgs]
    v, t, esc = version(), html.escape(c['titre']), html.escape
    defs = ''.join('<path id="s%d" d="%s" fill="currentColor"/>' % (i, d) for d, i in glyphes.items())
    donnees = {'notes': notes, 'battues': [battue(S, n) for n in S['niveaux']], 'origine': c['origine'], 'langues': [l for l, _ in LANGUES if l in S['paroles']]}
    noms = c.get('noms_niveaux', NIVEAUX)
    return '''<!doctype html>
<html lang="fr">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">
<title>%(t)s · Partitions de piano</title>
<link rel="preconnect" href="https://fonts.googleapis.com">
<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
<link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=Baloo+2:wght@600;800&display=swap">
<link rel="stylesheet" href="partitions.css?v=%(v)s">
<link rel="stylesheet" href="niveaux.css?v=%(v)s">
<link rel="stylesheet" href="points.css?v=%(v)s">
<script src="versions.js?v=%(v)s"></script>
</head>
<body class="chanson">
<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>%(defs)s</defs></svg>
<main>
<aside class="commandes">
<a class="retour" href="./">← Les chansons</a>
<h1><span aria-hidden="true">%(dessin)s</span> %(t)s</h1>
<button class="choix_niveau" type="button" aria-expanded="false" aria-controls="niveaux"></button>
<div class="niveaux" id="niveaux" role="group" aria-label="Niveau" hidden>
%(boutons)s
</div>
<div class="langues" role="group" aria-label="Langue des paroles">%(langues)s</div>
<div class="lancer"><button class="ecouter" type="button"><span class="signe" aria-hidden="true">▶</span><span class="mot">Écouter</span></button>
<button class="a_toi" type="button"><span class="signe" aria-hidden="true">🎹</span><span class="mot">À toi !</span></button>
<button class="en_rythme" type="button"><span class="signe" aria-hidden="true">🥁</span><span class="mot">En rythme</span></button></div>
<div class="tourner" role="group" aria-label="Tourner la page"><button class="av" type="button" aria-label="Page précédente">◀</button><span class="ou" aria-live="polite"></span><button class="ap" type="button" aria-label="Page suivante">▶</button></div>
</aside>
<div class="feuille">
<div class="guide" hidden><p class="consigne" aria-live="polite"></p><span class="battue" aria-hidden="true"></span><p class="entendu"></p><button class="passer" type="button">Passer cette note</button></div>
%(corps)s
<div class="balle" aria-hidden="true" hidden></div>
<div class="decompte" aria-hidden="true" hidden></div>
<div class="bravo" role="status" hidden></div>
</div>
</main>
<script>window.CHANSON = %(donnees)s;</script>
<script src="oreille.js?v=%(v)s"></script>
<script src="../joueurs/joueurs.js"></script>
<script src="../cartes/paquet.js"></script>
<script src="points.js?v=n13"></script>
<script src="niveaux.js?v=%(v)s"></script>
<script>Versions.jeu();</script>
</body>
</html>
''' % dict(t=t, v=v, defs=defs, dessin=esc(c['dessin']), corps='\n'.join(corps), donnees=json.dumps(donnees, separators=(',', ':')),
           langues=''.join('<button type="button" data-langue="%s" lang="%s" title="%s">%s</button>' % (l, l, n, '中' if l == 'zh' else l.upper()) for l, n in LANGUES if l in S['paroles']),
           boutons='\n'.join('<button class="niveau" type="button" data-adresse="n%d"><b>%d</b> <span>%s</span></button>' % (i + 1, i + 1, esc(x)) for i, x in enumerate(noms)))


def main():
    args = [a for a in sys.argv[1:] if not a.startswith('--')]
    if '--serrer' in sys.argv:   # les pages déjà gravées, sans rien regraver
        for nom in args or sorted(os.path.basename(f)[:-3] for f in glob.glob(ICI + '/chansons/*.py')):
            f = os.path.join(SITE, os.path.basename(nom).replace('.py', '').replace('.html', '') + '.html')
            h = open(f, encoding='utf-8', newline='').read()
            open(f, 'w', encoding='utf-8', newline='').write(serrer(h))
        return 0
    if '--tout' in sys.argv:
        args = sorted(os.path.basename(f)[:-3] for f in glob.glob(ICI + '/chansons/*.py'))
    if not args:
        print(__doc__); return 1
    rates = 0
    for nom in args:
        nom = os.path.basename(nom).replace('.py', '')
        try:
            S, dit = preparer(nom)
            main_ = sorted(S['c'].get('niveaux', {}))
            print('%s : %d notes de chant, écrits à la main : %s' % (nom, len(S['chant']), main_ or 'aucun'))
            for x in dit:
                print('  -', x)
            if '--verifier' not in sys.argv:
                h = serrer(page(S))
                open(os.path.join(SITE, nom + '.html'), 'w', encoding='utf-8').write(h)
                print('  %s.html, %d Ko' % (nom, len(h.encode()) // 1024))
        except Faute as e:
            rates += 1
            print('%s : FAUTE. %s' % (nom, e))
    return 1 if rates else 0


if __name__ == '__main__':
    sys.exit(main())
