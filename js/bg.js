// Board backgrounds: bright scenes. A static painting (cached per size) plus an optional animated layer.
window.BG=(()=>{
function rnd(seed){return()=>{seed=(seed*16807)%2147483647;return(seed-1)/2147483646}}
function lin(g,h,stops){const gr=g.createLinearGradient(0,0,0,h);stops.forEach((c,i)=>gr.addColorStop(i/(stops.length-1),c));return gr}
function circ(g,x,y,r,c){g.fillStyle=c;g.beginPath();g.arc(x,y,r,0,7);g.fill()}
function cloud(g,x,y,s,a=.9){g.fillStyle='rgba(255,255,255,'+a+')';g.beginPath();g.ellipse(x,y,s*1.1,s*.45,0,0,7);g.ellipse(x-s*.45,y-s*.15,s*.5,s*.4,0,0,7);g.ellipse(x+s*.3,y-s*.3,s*.6,s*.5,0,0,7);g.fill()}
function flower(g,x,y,r,c){for(let k=0;k<5;k++)circ(g,x+Math.cos(k*1.257)*r,y+Math.sin(k*1.257)*r,r*.75,c);circ(g,x,y,r*.6,'#ffd84a')}
const T=[
{name:'あおぞら',paint(g,w,h,S){g.fillStyle=lin(g,h,['#6cc4ff','#a8dcff','#e2f4ff']);g.fillRect(0,0,w,h);
  circ(g,w*.82,h*.08,S*.9,'rgba(255,250,200,.55)');circ(g,w*.82,h*.08,S*.55,'#fff6b8')},
 anim(g,w,h,S,t){const r=rnd(4);for(let i=0;i<6;i++){const sp=.004+r()*.006,y=h*(.12+r()*.8),s=S*(.6+r()*.7);const x=((t*sp*S/60+r()*w*2)%(w+s*4))-s*2;cloud(g,x,y,s,.85)}}},
{name:'ソーダ',paint(g,w,h,S){g.fillStyle=lin(g,h,['#e4fbfb','#aeeef2','#74d6e4']);g.fillRect(0,0,w,h);
  g.fillStyle='rgba(255,255,255,.5)';g.fillRect(0,0,w,S*.3)},
 anim(g,w,h,S,t){const r=rnd(11);g.strokeStyle='rgba(255,255,255,.9)';g.lineWidth=S*.03;
  for(let i=0;i<26;i++){const sp=.02+r()*.05,x0=r()*w,ph=r()*h,rad=S*(.05+r()*.12);
   const y=h-((t*sp*S/60+ph)%(h+S));const x=x0+Math.sin(t/700+i)*S*.15;g.beginPath();g.arc(x,y,rad,0,7);g.stroke()}}},
{name:'いちごミルク',paint(g,w,h,S){g.fillStyle='#ffe3ec';g.fillRect(0,0,w,h);
  for(let y=0;y*S*.5<h+S;y++)for(let x=0;x*S<w+S;x++)circ(g,(x+(y%2)*.5)*S,y*S*.5,S*.1,'#ffc6d8')}},
{name:'メロン',paint(g,w,h,S){g.fillStyle=lin(g,h,['#e9f9d6','#cdeeb0','#b4e294']);g.fillRect(0,0,w,h);
  g.strokeStyle='rgba(255,255,255,.75)';g.lineWidth=S*.04;g.lineJoin='round';const r=rnd(5);
  for(let i=0;i<18;i++){g.beginPath();let x=r()*w,y=r()*h;g.moveTo(x,y);for(let k=0;k<6;k++){x+=(r()-.5)*S*1.6;y+=(r()-.5)*S*1.6;g.lineTo(x,y)}g.stroke()}}},
{name:'ビスケット',paint(g,w,h,S){g.fillStyle='#f3d9a8';g.fillRect(0,0,w,h);
  const b=S*1.5,r=rnd(9);for(let y=0;y<h;y+=b)for(let x=0;x<w;x+=b){g.fillStyle='#f8e4bd';g.beginPath();g.roundRect(x+S*.08,y+S*.08,b-S*.16,b-S*.16,S*.18);g.fill();
   for(let k=0;k<3;k++)circ(g,x+b*(.25+r()*.5),y+b*(.25+r()*.5),S*.05,'#e1bd84')}}},
{name:'おはなばたけ',paint(g,w,h,S){g.fillStyle=lin(g,h,['#9fdcff','#d6f0ff','#f2fbff']);g.fillRect(0,0,w,h);
  cloud(g,w*.25,h*.12,S*.8);cloud(g,w*.75,h*.24,S*.6);
  g.fillStyle='#b9e88a';g.beginPath();g.moveTo(0,h);g.lineTo(0,h*.58);g.quadraticCurveTo(w*.35,h*.5,w*.7,h*.6);g.quadraticCurveTo(w*.9,h*.55,w,h*.58);g.lineTo(w,h);g.fill();
  g.fillStyle='#9fdc6c';g.beginPath();g.moveTo(0,h);g.lineTo(0,h*.74);g.quadraticCurveTo(w*.55,h*.64,w,h*.76);g.lineTo(w,h);g.fill();
  const r=rnd(21),cs=['#ff8fb3','#ffffff','#b7a6ff','#ffb36b'];
  for(let i=0;i<34;i++){const y=h*(.62+r()*.36);flower(g,r()*w,y,S*(.05+(y/h-.6)*.18),cs[i%4])}}},
{name:'うみ',paint(g,w,h,S){g.fillStyle=lin(g,h,['#b8f1f6','#6fd7e6','#3cb7d6']);g.fillRect(0,0,w,h);
  g.fillStyle='rgba(255,255,255,.22)';for(let i=0;i<4;i++){g.beginPath();const x=w*(.1+i*.28);g.moveTo(x,0);g.lineTo(x+S*.6,0);g.lineTo(x+S*1.6,h*.75);g.lineTo(x+S*.6,h*.75);g.fill()}
  g.fillStyle='#ffe9b0';g.beginPath();g.moveTo(0,h);g.lineTo(0,h*.93);g.quadraticCurveTo(w/2,h*.89,w,h*.94);g.lineTo(w,h);g.fill();
  const r=rnd(17);for(let i=0;i<5;i++){const x=r()*w,y=h*(.95+r()*.04);g.fillStyle='#ff9e8a';g.beginPath();for(let k=0;k<10;k++){const a=k*.628-1.57,rr=k%2?S*.05:S*.12;g.lineTo(x+Math.cos(a)*rr,y+Math.sin(a)*rr)}g.fill()}},
 anim(g,w,h,S,t){g.strokeStyle='rgba(40,170,110,.6)';g.lineWidth=S*.12;g.lineCap='round';
  for(const[x,len]of[[.1,2.4],[.18,1.6],[.86,2],[.94,2.8]]){g.beginPath();const bx=w*x;g.moveTo(bx,h*.95);for(let k=1;k<=6;k++)g.lineTo(bx+Math.sin(t/800+k*.8+x*9)*S*.18*k/3,h*.95-k*S*len/6);g.stroke()}
  g.strokeStyle='rgba(255,255,255,.8)';g.lineWidth=S*.025;const r=rnd(29);
  for(let i=0;i<10;i++){const sp=.02+r()*.03,x0=r()*w,ph=r()*h,rad=S*(.04+r()*.07);const y=h-((t*sp*S/60+ph)%(h+S));g.beginPath();g.arc(x0,y,rad,0,7);g.stroke()}}},
{name:'しましま',paint(g,w,h,S){g.fillStyle='#d9f6ee';g.fillRect(0,0,w,h);g.fillStyle='#bfeee1';
  for(let x=-h;x<w;x+=S*1.2){g.beginPath();g.moveTo(x,h);g.lineTo(x+S*.6,h);g.lineTo(x+S*.6+h,0);g.lineTo(x+h,0);g.fill()}}},
{name:'ゆきやま',paint(g,w,h,S){g.fillStyle=lin(g,h,['#8fcfff','#c4e6ff','#eef8ff']);g.fillRect(0,0,w,h);
  cloud(g,w*.3,h*.1,S*.7);
  g.fillStyle='#ffffff';g.beginPath();g.moveTo(0,h);g.lineTo(0,h*.62);g.lineTo(w*.32,h*.4);g.lineTo(w*.58,h*.64);g.lineTo(w*.8,h*.48);g.lineTo(w,h*.6);g.lineTo(w,h);g.fill();
  g.fillStyle='#d4e6f7';g.beginPath();g.moveTo(w*.32,h*.4);g.lineTo(w*.58,h*.64);g.lineTo(w*.4,h);g.lineTo(w*.32,h);g.fill();
  g.beginPath();g.moveTo(w*.8,h*.48);g.lineTo(w,h*.6);g.lineTo(w,h*.75);g.fill()},
 anim(g,w,h,S,t){const r=rnd(19);
  for(let i=0;i<40;i++){const sp=.015+r()*.03,x0=r()*w,ph=r()*h;const y=(t*sp*S/60+ph)%h;const x=x0+Math.sin(t/900+i)*S*.3,rad=S*(.03+r()*.04);
   circ(g,x,y,rad*1.25,'rgba(120,160,210,.35)');circ(g,x,y,rad,'#fff')}}},
{name:'レモン',paint(g,w,h,S){g.fillStyle='#fff8d6';g.fillRect(0,0,w,h);const r=rnd(13);
  for(let i=0;i<9;i++){const x=r()*w,y=r()*h,rad=S*(.5+r()*.4);circ(g,x,y,rad,'rgba(255,214,70,.45)');circ(g,x,y,rad*.86,'rgba(255,244,190,.9)');
   g.strokeStyle='rgba(255,214,70,.55)';g.lineWidth=S*.03;for(let k=0;k<8;k++){g.beginPath();g.moveTo(x,y);g.lineTo(x+Math.cos(k*.785)*rad*.8,y+Math.sin(k*.785)*rad*.8);g.stroke()}}}}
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
