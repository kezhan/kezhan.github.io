"""Chercher et vérifier des vidéos YouTube à montrer aux enfants. Titre, chaîne et durée viennent de YouTube, jamais de mémoire.
    python3 outils-jeux/youtube.py "1 jour 1 question volcan" …     les résultats : identifiant | titre | durée | chaîne
    python3 outils-jeux/youtube.py o IDENTIFIANT …                   titre et chaîne exacts d’une vidéo ; ERREUR si elle est retirée ou ne peut pas s’intégrer
Une vidéo se regarde avant d’être mise dans le site (videos/)."""
import json,re,sys,urllib.parse,urllib.request,concurrent.futures as F
H={'User-Agent':'Mozilla/5.0','Accept-Language':'fr-FR,fr;q=0.9','Cookie':'CONSENT=YES+1'}
def lire(u): return urllib.request.urlopen(urllib.request.Request(u,headers=H),timeout=20).read().decode('utf-8','replace')
def oembed(i):
    try: d=json.loads(lire('https://www.youtube.com/oembed?format=json&url='+urllib.parse.quote('https://www.youtube.com/watch?v='+i))); return d['title'],d['author_name'],d['author_url']
    except Exception as e: return ('ERREUR '+str(e),'','')
def chercher(q):
    try: t=lire('https://www.youtube.com/results?hl=fr&search_query='+urllib.parse.quote(q))
    except Exception as e: return [('ERREUR',str(e),'','')]
    r=[]
    for s in t.split('"videoRenderer":{')[1:]:
        s=s[:12000]; un=lambda m: (re.search(m,s) or [0,'?'])[1]
        r.append((un(r'"videoId":"([\w-]{11})"'),un(r'"title":\{"runs":\[\{"text":"((?:[^"\\]|\\.)*)"'),un(r'"simpleText":"(\d+:[\d:]+)"'),un(r'"ownerText":\{"runs":\[\{"text":"((?:[^"\\]|\\.)*)"')))
        if len(r)>=5: break
    return r
if __name__=='__main__':
    if sys.argv[1]=='o':
        for i in sys.argv[2:]: print(i,oembed(i))
    else:
        with F.ThreadPoolExecutor(3) as x:
            for q,r in zip(sys.argv[2:],x.map(chercher,sys.argv[2:])):
                print('##',q); [print('  ',*v,sep=' | ') for v in r]
