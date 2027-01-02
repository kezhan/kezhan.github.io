#!/usr/bin/env node
// node jeu-programme/outils/gel.js fr-ce2-francais [autres pages…] [--langue=en] : ouvre les cinq questions de chaque ligne et dit laquelle fige la page (plus aucune réponse en 5 s), avec l'endroit du code. Code 1 s'il y en a une.
// Les robots qui cliquent, eux, attendent sans fin devant une page figée : un robot qui ne dit plus rien pendant dix minutes n'est pas lent, il est bloqué.
'use strict';
const http=require('http'),fs=require('fs'),path=require('path'),R=path.join(__dirname,'../..'),LG=(process.argv.find(a=>a.startsWith('--langue='))||'--langue=en').slice(9);let total=0;
const srv=http.createServer((q,r)=>{let f=path.join(R,decodeURIComponent(q.url.split('?')[0]));if(/\/$/.test(f))f+='index.html';fs.readFile(f,(e,b)=>{if(e){r.writeHead(404);return r.end()}r.writeHead(200,{'content-type':{'.html':'text/html','.js':'text/javascript','.css':'text/css','.svg':'image/svg+xml'}[path.extname(f)]||'application/octet-stream'});r.end(b)})});
const T=(x,ms)=>Promise.race([x,new Promise((_,n)=>setTimeout(()=>n(new Error('GEL')),ms))]);
srv.listen(0,async()=>{const n=await require('playwright').chromium.launch();
for(const page of process.argv.slice(2).filter(a=>!a.startsWith('--'))){let p,c,L=null,i=0;const ouvre=async()=>{p=await n.newPage({viewport:{width:390,height:844},hasTouch:true});c=await p.context().newCDPSession(p);await c.send('Debugger.enable');await T(p.goto('http://127.0.0.1:'+srv.address().port+'/jeu-programme/?langue='+LG+'&presse&classe='+page),15000)};
 await ouvre();L=await T(p.evaluate(()=>Cahier.lignes().map(l=>l.cle)),8000);let gels=0;
 for(const l of L){try{for(let k=0;k<5;k++){await T(p.evaluate(([c,k])=>{Cahier.commencer(c);if(k)Cahier.passer(k)},[l,k]),5000);await T(p.waitForFunction(()=>Cahier.etat().pret),9000);}}catch(e){if(e.message!=='GEL'){console.log(l,e.message.slice(0,120));continue}gels++;total++;
  const pa=new Promise(r=>c.once('Debugger.paused',r));c.send('Debugger.pause').catch(()=>{});let x;try{x=await T(pa,5000)}catch(e){}
  console.log('GEL',l);if(x)for(const f of x.callFrames.slice(0,8)){let v='';try{v=(await T(c.send('Debugger.evaluateOnCallFrame',{callFrameId:f.callFrameId,expression:'(function(a){try{return [].map.call(a,function(x){return x&&x.nodeType?(x.outerHTML||x.data).slice(0,200):String(x).slice(0,200)}).join(" ¦ ")}catch(e){return ""}})(arguments)'}),3000)).result.value}catch(e){}console.log('   ',f.functionName,f.location.lineNumber+1+':'+f.location.columnNumber,v)}else console.log('   pas de pause');
  p.close().catch(()=>{});await ouvre();if(gels>=3)break}}
 console.log(page,L.length,'lignes,',gels,'gel(s)');}
process.exit(total?1:0)});
