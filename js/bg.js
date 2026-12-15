// Board backgrounds: a static painting (cached per size) plus an optional animated layer.
window.BG=(()=>{
function rnd(seed){return()=>{seed=(seed*16807)%2147483647;return(seed-1)/2147483646}}
function lin(g,h,stops){const gr=g.createLinearGradient(0,0,0,h);stops.forEach((c,i)=>gr.addColorStop(i/(stops.length-1),c));return gr}
function circ(g,x,y,r,c){g.fillStyle=c;g.beginPath();g.arc(x,y,r,0,7);g.fill()}
const T=[
{name:'よぞら',paint(g,w,h,S){g.fillStyle=lin(g,h,['#0d1233','#1c2257','#2b2a6e']);g.fillRect(0,0,w,h);
  const r=rnd(7);for(let i=0;i<70;i++)circ(g,r()*w,r()*h*.85,S*(.01+r()*.025),'rgba(255,255,255,'+(.3+r()*.5)+')');
  circ(g,w*.78,h*.12,S*.55,'#fff6c8');circ(g,w*.78+S*.22,h*.12-S*.12,S*.5,'#1a2052')},
 anim(g,w,h,S,t){const r=rnd(3);for(let i=0;i<14;i++){const x=r()*w,y=r()*h*.8,p=r()*6;const a=.5+.5*Math.sin(t/600+p);g.globalAlpha=a;g.strokeStyle='#fff';g.lineWidth=S*.02;const l=S*.09;g.beginPath();g.moveTo(x-l,y);g.lineTo(x+l,y);g.moveTo(x,y-l);g.lineTo(x,y+l);g.stroke()}g.globalAlpha=1}},
{name:'ソーダ',paint(g,w,h,S){g.fillStyle=lin(g,h,['#1593b5','#0d5f86','#0a3552']);g.fillRect(0,0,w,h);
  g.fillStyle='rgba(255,255,255,.08)';g.fillRect(0,0,w,S*.35)},
 anim(g,w,h,S,t){const r=rnd(11);g.strokeStyle='rgba(255,255,255,.35)';g.lineWidth=S*.025;
  for(let i=0;i<26;i++){const sp=.02+r()*.05,x0=r()*w,ph=r()*h,rad=S*(.05+r()*.12);
   const y=h-((t*sp*S/60+ph)%(h+S));const x=x0+Math.sin(t/700+i)*S*.15;g.beginPath();g.arc(x,y,rad,0,7);g.stroke()}}},
{name:'いちごミルク',paint(g,w,h,S){g.fillStyle='#8c2f55';g.fillRect(0,0,w,h);
  for(let y=0;y<h/S*2+1;y++)for(let x=0;x<w/S*2+1;x++)circ(g,(x+(y%2)*.5)*S*.5*2,y*S*.5,S*.09,'rgba(255,190,215,.22)')}},
{name:'メロン',paint(g,w,h,S){g.fillStyle=lin(g,h,['#3f8a48','#2d6b37','#1f4d28']);g.fillRect(0,0,w,h);
  g.strokeStyle='rgba(220,245,200,.25)';g.lineWidth=S*.035;const r=rnd(5);
  for(let i=0;i<18;i++){g.beginPath();let x=r()*w,y=r()*h;g.moveTo(x,y);for(let k=0;k<6;k++){x+=(r()-.5)*S*1.6;y+=(r()-.5)*S*1.6;g.lineTo(x,y)}g.stroke()}}},
{name:'チョコ',paint(g,w,h,S){g.fillStyle='#3e2216';g.fillRect(0,0,w,h);
  const b=S*1.5;for(let y=0;y<h;y+=b)for(let x=0;x<w;x+=b){g.fillStyle='#55301f';g.beginPath();g.roundRect(x+S*.08,y+S*.08,b-S*.16,b-S*.16,S*.12);g.fill();
   g.fillStyle='rgba(255,220,190,.08)';g.fillRect(x+S*.16,y+S*.16,b-S*.32,S*.12)}}},
{name:'ゆうやけ',paint(g,w,h,S){g.fillStyle=lin(g,h,['#ff9a5c','#e0567a','#6b2d6b','#3a1c48']);g.fillRect(0,0,w,h);
  circ(g,w*.3,h*.55,S*1.3,'rgba(255,230,150,.55)');
  g.fillStyle='#2e1638';g.beginPath();g.moveTo(0,h);g.lineTo(0,h*.72);g.quadraticCurveTo(w*.3,h*.6,w*.6,h*.74);g.quadraticCurveTo(w*.85,h*.66,w,h*.7);g.lineTo(w,h);g.fill();
  g.fillStyle='#241030';g.beginPath();g.moveTo(0,h);g.lineTo(0,h*.84);g.quadraticCurveTo(w*.5,h*.76,w,h*.86);g.lineTo(w,h);g.fill()}},
{name:'うみ',paint(g,w,h,S){g.fillStyle=lin(g,h,['#2a86c8','#145a96','#0a2c55']);g.fillRect(0,0,w,h);
  g.fillStyle='rgba(255,255,255,.07)';for(let i=0;i<4;i++){g.beginPath();const x=w*(.1+i*.28);g.moveTo(x,0);g.lineTo(x+S*.6,0);g.lineTo(x+S*1.6,h*.7);g.lineTo(x+S*.6,h*.7);g.fill()}
  g.fillStyle='#e8d29a';g.beginPath();g.moveTo(0,h);g.lineTo(0,h*.95);g.quadraticCurveTo(w/2,h*.92,w,h*.96);g.lineTo(w,h);g.fill()},
 anim(g,w,h,S,t){g.strokeStyle='rgba(60,160,90,.55)';g.lineWidth=S*.12;g.lineCap='round';
  for(const[x,len]of[[.12,2.6],[.2,1.8],[.85,2.2],[.92,3]]){g.beginPath();const bx=w*x;g.moveTo(bx,h*.96);for(let k=1;k<=6;k++)g.lineTo(bx+Math.sin(t/800+k*.8+x*9)*S*.18*k/3,h*.96-k*S*len/6);g.stroke()}}},
{name:'しましま',paint(g,w,h,S){g.fillStyle='#1f3b5c';g.fillRect(0,0,w,h);g.fillStyle='#26486f';
  for(let x=-h;x<w;x+=S*1.2){g.beginPath();g.moveTo(x,h);g.lineTo(x+S*.6,h);g.lineTo(x+S*.6+h,0);g.lineTo(x+h,0);g.fill()}}},
{name:'ゆきやま',paint(g,w,h,S){g.fillStyle=lin(g,h,['#3d5f8c','#5f84b0','#90acc9']);g.fillRect(0,0,w,h);
  g.fillStyle='#e9f1f8';g.beginPath();g.moveTo(0,h);g.lineTo(0,h*.62);g.lineTo(w*.32,h*.42);g.lineTo(w*.58,h*.64);g.lineTo(w*.8,h*.5);g.lineTo(w,h*.6);g.lineTo(w,h);g.fill();
  g.fillStyle='rgba(80,110,150,.35)';g.beginPath();g.moveTo(w*.32,h*.42);g.lineTo(w*.58,h*.64);g.lineTo(w*.4,h);g.lineTo(w*.32,h);g.fill();
  g.fillStyle='rgba(20,30,60,.35)';g.fillRect(0,0,w,h)},
 anim(g,w,h,S,t){const r=rnd(19);g.fillStyle='rgba(255,255,255,.8)';
  for(let i=0;i<45;i++){const sp=.015+r()*.03,x0=r()*w,ph=r()*h;const y=(t*sp*S/60+ph)%h;circ(g,x0+Math.sin(t/900+i)*S*.3,y,S*(.02+r()*.04),'rgba(255,255,255,.8)')}}},
{name:'レモン',paint(g,w,h,S){g.fillStyle='#5c4a12';g.fillRect(0,0,w,h);const r=rnd(13);
  for(let i=0;i<9;i++){const x=r()*w,y=r()*h,rad=S*(.5+r()*.4);circ(g,x,y,rad,'rgba(255,220,80,.16)');circ(g,x,y,rad*.85,'rgba(255,240,170,.08)');
   g.strokeStyle='rgba(255,220,80,.14)';g.lineWidth=S*.03;for(let k=0;k<8;k++){g.beginPath();g.moveTo(x,y);g.lineTo(x+Math.cos(k*.785)*rad*.8,y+Math.sin(k*.785)*rad*.8);g.stroke()}}}}
];
const cache={};
function get(i,w,h,S){
  const k=i+':'+w+'x'+h;
  if(!cache[k]){const c=document.createElement('canvas');c.width=w;c.height=h;T[i].paint(c.getContext('2d'),w,h,S);cache[k]=c}
  return cache[k];
}
function draw(g,i,w,h,S,t){g.drawImage(get(i,w,h,S),0,0);if(T[i].anim)T[i].anim(g,w,h,S,t)}
return{list:T.map(t=>t.name),draw};
})();
