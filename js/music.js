// Sample-based BGM: 5 original songs, each arranged to run 5-7 minutes.
window.Music=(()=>{
let ac=null,out=null,vol=.6,mode='seq',token=0,timer=null,onSong=null;
const sf={},loading={};
const REL={marimba:.15,glockenspiel:.5,flute:.12,vibraphone:.6,music_box:.6,steel_drums:.25,trumpet:.1,pizzicato_strings:.12,electric_piano_1:.35,acoustic_guitar_nylon:.3,string_ensemble_1:.5,acoustic_bass:.08,slap_bass_1:.06};
const LV={marimba:.9,glockenspiel:.35,flute:.75,vibraphone:.7,music_box:.55,steel_drums:.75,trumpet:.55,pizzicato_strings:.6,electric_piano_1:.5,acoustic_guitar_nylon:.6,string_ensemble_1:.3,acoustic_bass:1,slap_bass_1:.75};

const SONGS=[
{name:'ぷるぷるマーチ',bpm:132,key:60,mode:'major',len:330,seed:11,swing:0,mod:2,leadOct:1,
 lead:'marimba',alt:'glockenspiel',altOct:2,chord:'pizzicato_strings',bass:'acoustic_bass',arp:'glockenspiel',pad:null,
 prog:{A:[1,6,4,5,1,6,[4,5],1],B:[4,5,3,6,4,5,[2,5],5],C:[6,4,1,5,6,4,2,5]},
 bassP:'R.......5.......',comp:'....x.......x...',
 kick:'x.......x.......',snare:'....x.......x..x',hat:'x.x.x.x.x.x.x.x.',
 cells:['x...x...x...x...','x.x.x...x.x.x...','x...x.x.x.......','x.x.x.x.x...x...','x..xx...x...x...'],cad:'x...x...x.......'},
{name:'ソーダの泡',bpm:108,key:65,mode:'major',len:360,seed:23,swing:.33,mod:0,leadOct:0,seventh:1,
 lead:'flute',alt:'vibraphone',altOct:1,chord:'electric_piano_1',bass:'acoustic_bass',arp:'vibraphone',pad:null,
 prog:{A:[1,3,4,5,1,3,2,5],B:[4,4,3,6,2,2,5,5],C:[6,2,5,1,6,2,4,5]},
 bassP:'R.....R.5...3...',comp:'x.....x...x.....',
 kick:'x.........x.....',snare:'....x.......x...',hat:'x.x.x.x.x.x.x.x.',
 cells:['x..x..x...x.....','x.......x.x.x...','..x.x...x...x...','x...x..x....x...','x.x...x.x.......'],cad:'x...x.x.x.......'},
{name:'夜のゼリー工場',bpm:92,key:57,mode:'minor',len:390,seed:37,swing:.3,mod:0,leadOct:1,
 lead:'vibraphone',alt:'music_box',altOct:1,chord:'electric_piano_1',bass:'acoustic_bass',arp:'music_box',pad:'string_ensemble_1',
 prog:{A:[1,6,4,5,1,6,4,5],B:[4,7,3,6,2,5,1,5],C:[6,7,1,1,6,7,5,5]},
 bassP:'R...3...5...8...',comp:'..x.....x.x.....',
 kick:'x.....x...x.....',snare:'....x.......x...',hat:'x.x.x.x.x.x.x.x.',
 cells:['x.....x.x...x...','x...x...x.......','..x...x.x.x.x...','x.......x..x..x.'],cad:'x.......x.......'},
{name:'いちごの坂道',bpm:146,key:62,mode:'major',len:335,seed:41,swing:0,mod:1,leadOct:1,
 lead:'steel_drums',alt:'marimba',altOct:1,chord:'acoustic_guitar_nylon',bass:'slap_bass_1',arp:'marimba',pad:null,
 prog:{A:[1,5,6,3,4,1,4,5],B:[4,5,6,1,2,4,5,5],C:[6,5,4,5,6,5,4,5]},
 bassP:'R..R..R.5..5..8.',comp:'x..x..x.x..x..x.',
 kick:'x..x..x...x..x..',snare:'....x.......x...',hat:'xxxxxxxxxxxxxxxx',
 cells:['x.x.x.x.x.x.x...','x..x..x.x.x.x...','x.xxx.x.x...x...','x...x.x.x.x.x.x.'],cad:'x.x.x...x.......'},
{name:'連鎖フィーバー',bpm:164,key:64,mode:'minor',len:330,seed:53,swing:0,mod:2,leadOct:0,
 lead:'trumpet',alt:'glockenspiel',altOct:2,chord:'pizzicato_strings',bass:'slap_bass_1',arp:'glockenspiel',pad:'string_ensemble_1',
 prog:{A:[1,7,6,7,1,7,6,5],B:[6,7,1,1,6,7,5,5],C:[4,5,1,6,4,5,5,5]},
 bassP:'R.R.8.R.R.R.8.R.',comp:'x.x.x.x.x.x.x.x.',
 kick:'x...x...x...x...',snare:'....x.......x...',hat:'x.x.x.x.x.x.x.x.',
 cells:['x.x.x.xxx...x...','x..x..x.x.x.x.x.','xxx.x.x.x...x.x.','x.x...x.x.x.x...'],cad:'x.x.x.x.x.......'}];

const SC={major:[0,2,4,5,7,9,11],minor:[0,2,3,5,7,8,10]};
const semi=(sc,d)=>sc[((d%7)+7)%7]+12*Math.floor(d/7);
function chordSemis(s,deg){
  const r=deg-1,ds=s.seventh?[r,r+2,r+4,r+6]:[r,r+2,r+4],sc=SC[s.mode];
  const v=ds.map(d=>semi(sc,d));if(s.mode==='minor'&&deg===5)v[1]+=1;return v;
}
const chordAt=(p,bar,st)=>{const c=p[bar%p.length];const a=Array.isArray(c)?c:[c];return a[Math.min(a.length-1,Math.floor(st*a.length/16))]};
function rng(seed){return()=>{seed=seed+0x6D2B79F5|0;let t=Math.imul(seed^seed>>>15,1|seed);t=t+Math.imul(t^t>>>7,61|t)^t;return((t^t>>>14)>>>0)/4294967296}}
function cellEv(cell){const on=[];for(let i=0;i<16;i++)if(cell[i]==='x')on.push(i);return on.map((s,i)=>[s,Math.min((on[i+1]??16)-s,8)])}

// 8-bar melody: motif (bars 1-2), sequence (3-4), restatement (5-6), cadence (7-8)
function genMelody(s,prog,seed,endDeg,alt){
  let R=rng(seed);const pick=a=>a[Math.floor(R()*a.length)];
  const c0=pick(s.cells),c1=pick(s.cells),c6=pick(s.cells);
  const rh=[c0,c1,c0,c1,c0,c1,c6,s.cad];
  const tones=deg=>{const r=deg-1;return[r,r+2,r+4]};
  const clamp=v=>v<-3?-3+(-3-v):v>11?11-(v-11):v;
  const near=(v,ts)=>{let b=null;for(const t of ts)for(const o of[-14,-7,0,7,14]){const c=t+o;if(c<-3||c>11)continue;if(b===null||Math.abs(c-v)<Math.abs(b-v))b=c}return b};
  const notes=[],motif=[];let d=pick([2,4,4,7]),shift=0,k=0;
  for(let bar=0;bar<8;bar++){
    if(bar===6&&alt)R=rng(seed*7+99);
    if(bar===2){shift=near(motif[0],tones(chordAt(prog,2,0)))-motif[0];k=0}
    if(bar===4)k=0;
    const ev=cellEv(rh[bar]);
    ev.forEach(([st,len],i)=>{
      const ts=tones(chordAt(prog,bar,st)),strong=st%4===0;let nd;
      if(bar===7&&i===ev.length-1){nd=near(d,[endDeg]);len=Math.max(len,8)}
      else if(bar<2||bar>=6){nd=strong?near(d+pick([-2,-1,0,1,2]),ts):clamp(d+pick([-1,1,-1,1,2,-2,0]));if(bar<2)motif.push(nd)}
      else if(bar<4){nd=clamp(motif[k++]+shift);if(strong)nd=near(nd,ts)}
      else nd=motif[k++];
      d=nd;notes.push({bar,st,len,d:nd});
    });
  }
  const m={};for(const n of notes)m[n.bar*16+n.st]=n;return m;
}

function arrange(s){
  const barSec=240/s.bpm,total=Math.round(s.len/barSec),form=['A','A','B','A','C','B','A','A'];
  const secs=[{t:'I',bars:4}];let bars=4,count={A:0,B:0,C:0};
  outer:for(;;){for(const t of form){if(bars+8+4>total)break outer;secs.push({t,bars:8,n:count[t]++,tr:0});bars+=8}}
  secs.push({t:'O',bars:4});
  let acc=0;for(const x of secs){x.tr=s.mod&&acc>=total*.7?s.mod:0;acc+=x.bars}
  return secs;
}

// ---- audio ----
function init(ctx){
  if(ac)return;ac=ctx;out=ac.createGain();out.gain.value=vol;
  const comp=ac.createDynamicsCompressor();comp.threshold.value=-16;comp.ratio.value=4;
  out.connect(comp).connect(ac.destination);
}
function loadScript(src){return new Promise((res,rej)=>{const e=document.createElement('script');e.src=src;e.onload=res;e.onerror=rej;document.head.appendChild(e)})}
function b64(str){const bin=atob(str),u=new Uint8Array(bin.length);for(let i=0;i<bin.length;i++)u[i]=bin.charCodeAt(i);return u.buffer}
function loadInst(name){
  if(!loading[name])loading[name]=(async()=>{
    if(!(window.JELLY_SF&&JELLY_SF[name]))await loadScript('sounds/'+name+'.js');
    const raw=JELLY_SF[name],o={notes:[],buf:{}};
    await Promise.all(Object.keys(raw).map(async k=>{o.buf[k]=await ac.decodeAudioData(b64(raw[k]));o.notes.push(+k)}));
    o.notes.sort((a,b)=>a-b);delete JELLY_SF[name];sf[name]=o;return o;
  })();
  return loading[name];
}
const instsOf=s=>[s.lead,s.alt,s.chord,s.bass,s.arp,s.pad].filter(Boolean);
function note(name,m,t,dur,vel,pan=0){
  const o=sf[name];if(!o||!o.notes.length)return;
  let b=o.notes[0];for(const n of o.notes)if(Math.abs(n-m)<Math.abs(b-m))b=n;
  const src=ac.createBufferSource();src.buffer=o.buf[b];src.playbackRate.value=2**((m-b)/12);
  const g=ac.createGain(),rel=REL[name]||.15,lv=vel*(LV[name]||1);
  g.gain.setValueAtTime(lv,t);g.gain.setValueAtTime(lv,t+dur);g.gain.linearRampToValueAtTime(0,t+dur+rel);
  let n=src.connect(g);
  if(pan&&ac.createStereoPanner){const p=ac.createStereoPanner();p.pan.value=pan;n=n.connect(p)}
  n.connect(out);src.start(t);src.stop(t+dur+rel+.05);
}
let noise=null;
function drum(type,t,v){
  if(type==='k'){
    const o=ac.createOscillator(),g=ac.createGain();
    o.frequency.setValueAtTime(140,t);o.frequency.exponentialRampToValueAtTime(42,t+.13);
    g.gain.setValueAtTime(v*.9,t);g.gain.exponentialRampToValueAtTime(.001,t+.3);
    o.connect(g).connect(out);o.start(t);o.stop(t+.32);return;
  }
  if(!noise){noise=ac.createBuffer(1,ac.sampleRate*.4,ac.sampleRate);const d=noise.getChannelData(0);for(let i=0;i<d.length;i++)d[i]=Math.random()*2-1}
  const s=ac.createBufferSource(),f=ac.createBiquadFilter(),g=ac.createGain(),sn=type==='s';
  s.buffer=noise;f.type='highpass';f.frequency.value=sn?1200:7000;
  const d=sn?.16:.045;g.gain.setValueAtTime(v*(sn?.4:.13),t);g.gain.exponentialRampToValueAtTime(.001,t+d);
  s.connect(f).connect(g).connect(out);s.start(t);s.stop(t+d+.02);
  if(sn){const o=ac.createOscillator(),g2=ac.createGain();o.type='triangle';o.frequency.value=190;g2.gain.setValueAtTime(v*.25,t);g2.gain.exponentialRampToValueAtTime(.001,t+.08);o.connect(g2).connect(out);o.start(t);o.stop(t+.1)}
}

// ---- sequencer ----
let song,secs,si,bar,step,nextT,cur,idx=0;
function prepSection(){
  const x=secs[si];
  if(x.t==='I'){x.prog=song.prog.A.slice(0,4);x.mel={}}
  else if(x.t==='O'){x.prog=[4,5,1,1];x.mel={[3*16]:{bar:3,st:0,len:16,d:7}}}
  else{
    x.prog=song.prog[x.t];
    const code={A:1,B:2,C:3}[x.t];
    x.mel=genMelody(song,x.prog,song.seed*10+code,x.t==='A'?0:4,x.t==='A'&&x.n%2===1);
  }
  cur=x;
}
function playStep(t,sd){
  const x=cur,key=song.key+(x.tr||0),deg=chordAt(x.prog,bar,step),cs=chordSemis(song,deg);
  const t2=t+(step%4===2?song.swing*sd:0);
  const full=x.t==='A'||x.t==='B',brk=x.t==='C',edge=x.t==='I'||x.t==='O';
  const lastBar=x.t==='O'&&bar===3;
  // drums
  if(lastBar){if(step===0)drum('k',t,1)}
  else{
    if(song.hat[step]==='x'&&!(brk&&step%4))drum('h',t2,step%4?.6:1);
    if(!edge&&song.kick[step]==='x'&&!(brk&&step%8))drum('k',t,1);
    if(full&&song.snare[step]==='x')drum('s',t,1);
  }
  // bass
  const bt=song.bassP[step];
  if(bt!=='.'&&!(lastBar&&step)){
    let len=1;while(step+len<16&&song.bassP[step+len]==='.')len++;
    const base=song.key-24+(x.tr||0),r=cs[0]%12;
    const off={R:0,'5':7,'8':12,'3':cs[1]-cs[0]}[bt];
    note(song.bass,base+r+off,t2,lastBar?2:len*sd*.9,brk?.6:.85);
  }
  // chords
  const vo=cs.slice(0,song.seventh?4:3).map(s=>{let n=key+s;if(n>key+9)n-=12;return n});
  if(!brk&&!lastBar&&song.comp[step]==='x'){
    let len=1;while(step+len<16&&song.comp[step+len]==='.')len++;
    for(const n of vo)note(song.chord,n,t2,Math.min(len,4)*sd*.85,edge?.45:.55,-.25);
  }
  if(song.pad&&step===0&&(brk||full))for(const n of vo)note(song.pad,n,t,16*sd,.5,.2);
  if(lastBar&&step===0)for(const n of vo)note(song.pad||song.chord,n,t,2.2,.6);
  // arpeggio
  if(song.arp&&step%2===0&&(x.t==='B'||(x.t==='A'&&x.n>=2))){
    const seq=[0,1,2,1,2,1,0,1];
    note(song.arp,key+12+cs[seq[step/2%8]%cs.length],t2,sd*1.5,.3,.35);
  }
  // melody
  const m=x.mel[bar*16+step];
  if(m){
    let semis=semi(SC[song.mode],m.d);
    if(song.mode==='minor'&&deg===5&&((m.d%7)+7)%7===6)semis+=1;
    const dur=m.len*sd*.92;
    if(brk)note(song.alt,key+12*song.altOct+semis,t2,dur,.7);
    else{
      note(song.lead,key+12*song.leadOct+semis,t2,dur,.8,.1);
      if(x.t==='A'&&x.n%3===2||lastBar)note(song.alt,key+12*song.altOct+semis,t2,dur,.35,-.1);
    }
  }
}
function tick(){
  const sd=60/song.bpm/4;
  while(nextT<ac.currentTime+.2){
    playStep(nextT,sd);nextT+=sd;
    if(++step===16){step=0;if(++bar>=cur.bars){bar=0;if(++si>=secs.length){finish();return}prepSection()}}
  }
}
function finish(){
  clearInterval(timer);timer=null;
  if(mode==='off')return;
  const n=mode==='seq'?(idx+1)%SONGS.length:idx;
  const my=token;setTimeout(()=>{if(my===token)play(n)},1500);
}
async function play(i){
  stop();if(!ac||mode==='off')return;
  const my=++token;idx=i;
  const s=SONGS[i];onSong&&onSong(s.name+'（よみこみ中）');
  try{await Promise.all(instsOf(s).map(loadInst))}catch(e){onSong&&onSong('BGMを読み込めませんでした');return}
  if(my!==token)return;
  song=s;secs=arrange(s);si=0;bar=0;step=0;prepSection();
  nextT=ac.currentTime+.1;timer=setInterval(tick,25);
  onSong&&onSong('♪ '+s.name);
  const nx=SONGS[(i+1)%SONGS.length];instsOf(nx).forEach(n=>loadInst(n).catch(()=>{}));
}
function stop(){token++;if(timer){clearInterval(timer);timer=null}}
function setMode(m){
  mode=m;
  if(m==='off'){stop();onSong&&onSong('BGM なし');return}
  if(!ac)return;
  play(m==='seq'?(timer?idx:0):+m);
}
function setVol(v){vol=v;if(out)out.gain.value=v}
function songLength(i){const s=SONGS[i],b=arrange(s).reduce((a,x)=>a+x.bars,0);return b*240/s.bpm}
return{init,play,stop,setMode,setVol,SONGS,songLength,get mode(){return mode},set onSong(f){onSong=f},start(){if(mode!=='off'&&!timer)play(mode==='seq'?idx:+mode)}};
})();
