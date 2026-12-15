{
const C=6,R=13; // row 0 is hidden above the board
let S=120;
const COL=[
 {b:'#ff4f7a',l:'#ffc2d3',d:'#b8164a'},
 {b:'#45c96d',l:'#c4f5cf',d:'#1d7e3c'},
 {b:'#3d8bff',l:'#c4dcff',d:'#1a4fb0'},
 {b:'#ffc21a',l:'#fff0b3',d:'#b07c00'},
 {b:'#a660ff',l:'#e3cbff',d:'#6a2cc0'},
 {b:'#c3c6d6',l:'#ffffff',d:'#6f7388'}];
const GARB=5,NCOL=4;
const DX=[0,1,0,-1],DY=[-1,0,1,0];
const CHAIN=[0,8,16,32,64,96,128,160,192,224,256,288,320,352,384,416,448,480,512];
const CPU_NAME=['よわい','ふつう','つよい'];
const $=id=>document.getElementById(id);
const store={get(k,d){try{const v=localStorage.getItem(k);return v===null?d:v}catch(e){return d}},set(k,v){try{localStorage.setItem(k,v)}catch(e){}}};

let boards=[],pairs=[],running=false,paused=false,elapsed=0,ac=null,sfx=null;
let theme=+store.get('jelly-bg',0)||0,bgMode=store.get('jelly-bgmode','fixed'),hi=+store.get('jelly-hi',0)||0;
let setup={n:+store.get('jelly-n',1)||1,slots:JSON.parse(store.get('jelly-slots','["h","c1","c1","c1"]'))};

// ---- sound effects ----
function tone(f,d=.08,type='sine',v=.08,slide=0){
  if(!ac)return;
  const o=ac.createOscillator(),gn=ac.createGain(),t=ac.currentTime;
  o.type=type;o.frequency.setValueAtTime(f,t);if(slide)o.frequency.exponentialRampToValueAtTime(f*slide,t+d);
  gn.gain.setValueAtTime(v,t);gn.gain.exponentialRampToValueAtTime(.001,t+d);
  o.connect(gn).connect(sfx);o.start(t);o.stop(t+d+.02);
}
const rnd=()=>Math.floor(Math.random()*NCOL);
function pairAt(i){while(pairs.length<=i)pairs.push({a:rnd(),b:rnd()});return pairs[i]}
const cell=c=>({c,oy:0,vy:0,sq:0,pop:0});

// ---- simulation helpers shared by boards and the CPU ----
function findGroups(get){
  const seen=Array.from({length:R},()=>Array(C).fill(false)),out=[];
  for(let y=1;y<R;y++)for(let x=0;x<C;x++){
    const c0=get(x,y);if(seen[y][x]||c0<0||c0===GARB)continue;
    const st=[[x,y]],gp=[];seen[y][x]=true;
    while(st.length){
      const[px,py]=st.pop();gp.push([px,py]);
      for(let k=0;k<4;k++){
        const qx=px+DX[k],qy=py+DY[k];
        if(qx<0||qx>=C||qy<1||qy>=R||seen[qy][qx])continue;
        if(get(qx,qy)===c0){seen[qy][qx]=true;st.push([qx,qy])}
      }
    }
    if(gp.length>=4)out.push(gp);
  }
  return out;
}

class Board{
  constructor(i,slot,el){
    this.i=i;this.el=el;this.cpu=slot[0]==='c'?+slot[1]:-1;
    this.cv=el.querySelector('.cv');this.g=this.cv.getContext('2d');
    this.nx=el.querySelector('.nx');this.ng=this.nx.getContext('2d');
    this.scEl=el.querySelector('.sc');this.garEl=el.querySelector('.gar');this.ovEl=el.querySelector('.bov');
    this.S=120;this.keys=null;this.pad=null;this.padPrev={};this.padRep={};
    this.grid=Array.from({length:R},()=>Array(C).fill(null));this.phase='idle';this.parts=[];this.texts=[];this.score=0;
  }
  get human(){return this.cpu<0}
  reset(){
    this.grid=Array.from({length:R},()=>Array(C).fill(null));
    this.qi=0;this.score=0;this.chain=0;this.maxChain=0;this.parts=[];this.texts=[];
    this.pending=0;this.carry=0;this.alive=true;this.soft=false;this.cur=null;this.ai=null;
    this.ovEl.hidden=true;this.spawn();
  }
  spawn(){
    const p=pairAt(this.qi++);
    this.cur={x:2,y:1,r:0,a:p.a,b:p.b};this.acc=0;this.lockT=0;this.lockMoves=0;this.garbDone=false;this.chain=0;
    if(this.grid[1][2]){this.lose();return}
    this.phase='fall';
    if(!this.human)this.plan();
  }
  child(p){return[p.x+DX[p.r],p.y+DY[p.r]]}
  free(x,y){return x>=0&&x<C&&y<R&&(y<0||!this.grid[y][x])}
  fits(p){const[cx,cy]=this.child(p);return this.free(p.x,p.y)&&this.free(cx,cy)}
  grounded(){return!this.fits({...this.cur,y:this.cur.y+1})}
  touched(){if(this.grounded()&&this.lockMoves<15){this.lockT=0;this.lockMoves++}}
  move(d){
    if(this.phase!=='fall')return false;
    const p={...this.cur,x:this.cur.x+d};
    if(!this.fits(p))return false;
    this.cur=p;this.touched();if(this.human)tone(330,.04,'triangle',.04);return true;
  }
  rotate(dir){
    if(this.phase!=='fall')return false;
    const c=this.cur,nr=(c.r+dir+4)%4;
    const tries=[{...c,r:nr},{...c,r:nr,x:c.x-DX[nr]},{...c,r:nr,y:c.y-DY[nr]},{...c,r:(c.r+2)%4},{...c,r:(c.r+2)%4,y:c.y-1}];
    for(const p of tries)if(p.y>=0&&this.fits(p)){this.cur=p;this.touched();if(this.human)tone(520,.06,'sine',.05,1.4);return true}
    return false;
  }
  hardDrop(){
    if(this.phase!=='fall')return;
    let n=0;while(!this.grounded()){this.cur.y++;n++}
    this.score+=n*2;this.lock();
  }
  input(a,rep){
    if(!running||paused||!this.alive)return;
    if(a==='L')this.move(-1);else if(a==='R')this.move(1);else if(a==='D')this.soft=true;
    else if(a==='RR')this.rotate(1);else if(a==='RL')this.rotate(-1);else if(a==='H'&&!rep)this.hardDrop();
  }
  lock(){
    const c=this.cur,[cx,cy]=this.child(c);
    if(c.y>=0)this.grid[c.y][c.x]=Object.assign(cell(c.a),{sq:1});
    if(cy>=0)this.grid[cy][cx]=Object.assign(cell(c.b),{sq:1});
    this.cur=null;if(this.human)tone(180,.1,'sine',.08,.6);
    this.gravity();this.phase='settle';
  }
  gravity(){
    for(let x=0;x<C;x++){
      let w=R-1;
      for(let y=R-1;y>=0;y--){
        const c=this.grid[y][x];if(!c)continue;
        if(w!==y){this.grid[w][x]=c;this.grid[y][x]=null;c.oy-=(w-y);c.vy=0}
        w--;
      }
    }
  }
  checkClear(){
    const gs=findGroups((x,y)=>this.grid[y][x]?this.grid[y][x].c:-1);
    if(!gs.length){
      if(this.pending>0&&!this.garbDone){this.garbDone=true;this.dropGarbage();this.phase='settle';return}
      this.spawn();return;
    }
    this.chain++;this.maxChain=Math.max(this.maxChain,this.chain);
    let n=0,bonus=CHAIN[Math.min(this.chain-1,CHAIN.length-1)];
    const cols=new Set();
    for(const gp of gs){
      n+=gp.length;if(gp.length>4)bonus+=Math.min(10,gp.length-3);
      cols.add(this.grid[gp[0][1]][gp[0][0]].c);
      for(const[x,y]of gp){
        this.grid[y][x].pop=1;
        for(let k=0;k<4;k++){const q=this.grid[y+DY[k]]?.[x+DX[k]];if(q&&q.c===GARB&&y+DY[k]>=1)q.pop=1}
      }
    }
    bonus+=[0,0,3,6,12,24][cols.size];
    const gained=n*10*Math.max(1,bonus);this.score+=gained;
    this.attack(gained);
    const[cx,cy]=gs[0][0];
    this.texts.push({x:(cx+.5),y:(cy-.5),s:this.chain>1?this.chain+'れんさ！':'ぷるん！',t:0});
    if(this.human||boards.length===1)[0,4,7,12].forEach((st,i)=>setTimeout(()=>tone(440*2**((st+this.chain*2)/12),.12,'sine',.07),i*55));
    this.phase='pop';this.popT=0;
  }
  attack(gained){
    if(boards.length<2)return;
    let att=Math.floor((gained+this.carry)/70);this.carry=(gained+this.carry)%70;
    const off=Math.min(this.pending,att);this.pending-=off;att-=off;
    if(att<=0)return;
    if(this.chain===1||!this.target||!this.target.alive){
      const opp=boards.filter(b=>b!==this&&b.alive);
      this.target=opp[Math.floor(Math.random()*opp.length)];
    }
    if(this.target)this.target.pending+=att;
  }
  dropGarbage(){
    const n=Math.min(this.pending,30);this.pending-=n;
    const cnt=Array(C).fill(Math.floor(n/C)),cols=[0,1,2,3,4,5].sort(()=>Math.random()-.5);
    for(let i=0;i<n%C;i++)cnt[cols[i]]++;
    for(let x=0;x<C;x++){
      let h=0;while(h<R&&this.grid[R-1-h][x])h++;
      for(let k=0;k<cnt[x];k++){
        const y=R-1-h-k;if(y<0)break;
        this.grid[y][x]=Object.assign(cell(GARB),{oy:-R-Math.random()*.6});
      }
    }
    if(this.human)tone(120,.25,'square',.05,.5);
  }
  finishPop(){
    for(let y=0;y<R;y++)for(let x=0;x<C;x++){
      const c=this.grid[y][x];
      if(c&&c.pop){
        for(let i=0;i<8;i++){const a=Math.random()*6.28,v=2+Math.random()*7;this.parts.push({x:x+.5,y:y-.5,vx:Math.cos(a)*v/120,vy:(Math.sin(a)*v-4)/120,l:1,c:c.c,r:(8+Math.random()*14)/120})}
        this.grid[y][x]=null;
      }
    }
    this.gravity();this.phase='settle';
  }
  lose(){
    this.alive=false;this.phase='dead';this.cur=null;this.ai=null;
    this.ovEl.textContent=boards.length>1?'まけ…':'';this.ovEl.hidden=boards.length<2;
    if(this.human)tone(300,.5,'triangle',.08,.3);
    checkEnd();
  }
  speed(){
    const lvl=boards.length>1?Math.min(12,Math.floor(elapsed/25000)):Math.min(12,Math.floor(this.score/3000));
    return this.soft?40:Math.max(120,800-lvl*55);
  }
  update(dt){
    const k=dt/16;
    for(const p of this.parts){p.x+=p.vx*k;p.y+=p.vy*k;p.vy+=.5/120*k;p.l-=dt/700}
    this.parts=this.parts.filter(p=>p.l>0);
    for(const t of this.texts)t.t+=dt;this.texts=this.texts.filter(t=>t.t<1100);
    for(const row of this.grid)for(const c of row)if(c&&c.sq>0)c.sq=Math.max(0,c.sq-dt/420);
    if(this.phase==='fall'){
      if(!this.human)this.think(dt);
      if(this.phase!=='fall')return;
      const gi=this.speed();
      if(this.soft&&!this.grounded())this.lockT=0;
      this.acc+=dt;
      while(this.acc>=gi){this.acc-=gi;if(!this.grounded()){this.cur.y++;if(this.soft)this.score+=1}}
      if(this.grounded()){this.acc=0;this.lockT+=dt;if(this.lockT>(this.soft?120:500))this.lock()}
    }else if(this.phase==='settle'){
      let moving=false;
      for(let y=0;y<R;y++)for(let x=0;x<C;x++){
        const c=this.grid[y][x];if(!c||c.oy>=0)continue;
        c.vy+=dt*.00009;c.oy+=c.vy*dt;
        if(c.oy>=0){c.oy=0;c.vy=0;c.sq=1}else moving=true;
      }
      if(!moving)this.checkClear();
    }else if(this.phase==='pop'){
      this.popT+=dt;if(this.popT>520)this.finishPop();
    }
  }

  // ---- CPU ----
  plan(){
    const lv=this.cpu,g0=this.grid.map(r=>r.map(c=>c?c.c:-1)),c=this.cur,nx=pairAt(this.qi);
    const danger=heights(g0)[2]>=8;
    let best=-1e9,bm=null;
    for(const m of MOVES){
      const r1=simPlace(g0,m,c.a,c.b,lv,danger);if(!r1)continue;
      let v=r1.v;
      if(lv>=1&&r1.chain===0){
        let b2=-1e9;for(const m2 of MOVES){const r2=simPlace(r1.g,m2,nx.a,nx.b,lv,danger);if(r2&&r2.v>b2)b2=r2.v}
        if(b2>-1e9)v=v*.5+b2*(lv===2?.75:.5);
      }
      v+=(Math.random()-.5)*[140,40,6][lv];
      if(v>best){best=v;bm=m}
    }
    this.ai=bm?{x:bm.x,r:bm.r,t:-[500,280,150][lv],tries:0}:null;
  }
  think(dt){
    const a=this.ai;if(!a)return;
    a.t+=dt;const step=[260,130,55][this.cpu];
    if(a.t<step)return;a.t=0;
    const c=this.cur;
    if(c.r!==a.r&&a.tries<6){const d=(a.r-c.r+4)%4;if(!this.rotate(d===3?-1:1))a.tries++;return}
    if(c.x!==a.x&&a.tries<6){if(!this.move(Math.sign(a.x-c.x)))a.tries=6;return}
    if(this.cpu===2)this.hardDrop();else this.soft=true;
    this.ai=null;
  }
  draw(now){
    S=this.S;const g=this.g,W=C*S,H=12*S;
    BG.draw(g,theme,W,H,S,now);
    g.fillStyle='rgba(255,255,255,.07)';
    for(let y=0;y<12;y++)for(let x=0;x<C;x++){g.beginPath();g.arc((x+.5)*S,(y+.5)*S,S*.05,0,7);g.fill()}
    g.strokeStyle='rgba(255,93,143,.7)';g.lineWidth=S*.07;g.lineCap='round';
    const mx=2.5*S,my=.5*S,q=S*.18;g.beginPath();g.moveTo(mx-q,my-q);g.lineTo(mx+q,my+q);g.moveTo(mx+q,my-q);g.lineTo(mx-q,my+q);g.stroke();
    drawCells(g,this.grid,this.phase==='pop'?this.popT:0,!!(this.grid[2][2]||this.grid[3][2]));
    const cur=this.cur;
    if(cur&&this.phase==='fall'){
      const[cx,cy]=this.child(cur);
      const land=x=>{let y=-1;while(y+1<R&&!this.grid[y+1][x])y++;return y};
      g.globalAlpha=.3;
      if(cur.x===cx){const ly=land(cur.x),top=cur.r===0;blob(g,(cur.x+.5)*S,(ly-.5)*S,top?cur.a:cur.b,{noFace:1,scale:.55});blob(g,(cur.x+.5)*S,(ly-1.5)*S,top?cur.b:cur.a,{noFace:1,scale:.55})}
      else{blob(g,(cur.x+.5)*S,(land(cur.x)-.5)*S,cur.a,{noFace:1,scale:.55});blob(g,(cx+.5)*S,(land(cx)-.5)*S,cur.b,{noFace:1,scale:.55})}
      g.globalAlpha=1;
      const f=this.grounded()?0:Math.min(1,this.acc/this.speed());
      const wob=Math.sin(now/180)*.04;
      blob(g,(cx+.5)*S,(cy+f-.5)*S,cur.b,{sq:wob>0?wob:0});
      blob(g,(cur.x+.5)*S,(cur.y+f-.5)*S,cur.a,{glow:1});
    }
    for(const p of this.parts){g.globalAlpha=Math.max(0,p.l);g.fillStyle=COL[p.c].b;g.beginPath();g.arc(p.x*S,p.y*S,p.r*S*p.l,0,7);g.fill()}
    g.globalAlpha=1;
    g.textAlign='center';g.font=Math.round(S*.53)+'px "Mochiy Pop One",sans-serif';
    for(const t of this.texts){
      const k=t.t/1100,sc=k<.15?k/.15*1.2:1.2-.2*Math.min(1,(k-.15)/.2);
      g.save();g.globalAlpha=1-Math.max(0,(k-.7)/.3);g.translate(Math.min(Math.max(t.x*S,S*1.7),W-S*1.7),t.y*S-k*S*.7);g.scale(sc,sc);
      g.lineWidth=S*.12;g.strokeStyle='#1b2142';g.strokeText(t.s,0,0);g.fillStyle='#ffd23f';g.fillText(t.s,0,0);g.restore();
    }
    this.drawNext();
    this.scEl.textContent=this.score.toLocaleString();
    const p=this.pending,key=p+'';
    if(this.garEl.dataset.k!==key){
      this.garEl.dataset.k=key;
      const big=Math.floor(p/30),mid=Math.floor(p%30/6),sm=p%6;
      this.garEl.innerHTML='<i class="g30"></i>'.repeat(Math.min(big,6))+'<i class="g6"></i>'.repeat(mid)+'<i class="g1"></i>'.repeat(sm);
    }
  }
  drawNext(){
    const ng=this.ng,w=this.nx.width,h=this.nx.height;
    ng.clearRect(0,0,w,h);
    if(!this.alive||this.phase==='idle')return;
    const s0=S;S=120;const sc=w/(S*1.3);
    ng.save();ng.scale(sc,sc);
    [pairAt(this.qi),pairAt(this.qi+1)].forEach((p,i)=>{
      ng.save();ng.translate(S*.65,i?S*2.55:S*.6);const s=i?.62:1;ng.scale(s,s);
      blob(ng,0,0,p.b);blob(ng,0,S,p.a);ng.restore();
    });
    ng.restore();S=s0;
  }
}

const MOVES=[];for(let r=0;r<4;r++)for(let x=0;x<C;x++){const cx=x+DX[r];if(cx>=0&&cx<C)MOVES.push({x,r})}
function heights(g){return Array.from({length:C},(_,x)=>{let h=0;while(h<R&&g[R-1-h][x]>=0)h++;return h})}
function simPlace(g0,m,a,b,lv,danger){
  const g=g0.map(r=>r.slice()),cx=m.x+DX[m.r];
  const top=x=>{let y=R-1;while(y>=0&&g[y][x]>=0)y--;return y};
  // columns between spawn and target must be reachable
  for(let x=Math.min(2,m.x,cx);x<=Math.max(2,m.x,cx);x++)if(g[1][x]>=0)return null;
  if(m.r===0||m.r===2){
    const y=top(m.x);if(y<1)return null;
    const lo=m.r===0?a:b,hi=m.r===0?b:a;g[y][m.x]=lo;g[y-1][m.x]=hi;
  }else{
    const y1=top(m.x),y2=top(cx);if(y1<0||y2<0)return null;g[y1][m.x]=a;g[y2][cx]=b;
  }
  let chain=0,cleared=0;
  for(;;){
    const gs=findGroups((x,y)=>g[y][x]);if(!gs.length)break;
    chain++;
    for(const gp of gs)for(const[x,y]of gp){
      g[y][x]=-1;cleared++;
      for(let k=0;k<4;k++){const qx=x+DX[k],qy=y+DY[k];if(qy>=1&&qy<R&&qx>=0&&qx<C&&g[qy][qx]===GARB)g[qy][qx]=-1}
    }
    for(let x=0;x<C;x++){let w=R-1;for(let y=R-1;y>=0;y--){const v=g[y][x];if(v<0)continue;g[y][x]=-1;g[w--][x]=v}}
  }
  const hs=heights(g);
  if(g[1][2]>=0)return{g,v:-1e6,chain};
  let v=0;
  if(chain>0)v+=chain>=2?chain*chain*160+cleared*4:(danger||lv===0?150:-30);
  if(danger)v+=chain*300;
  for(let y=1;y<R;y++)for(let x=0;x<C;x++){
    const c=g[y][x];if(c<0||c===GARB)continue;
    if(x+1<C&&g[y][x+1]===c)v+=10;
    if(y+1<R&&g[y+1][x]===c)v+=12;
  }
  for(let x=0;x<C;x++)v-=Math.max(0,hs[x]-7)*25;
  v-=Math.max(0,hs[2]-6)*60+Math.max(0,hs[3]-8)*30;
  const mx=Math.max(...hs),mn=Math.min(...hs);v-=(mx-mn)*4;
  return{g,v,chain};
}

// ---- drawing ----
function blob(ctx,x,y,c,o={}){
  const k=COL[c],r=S*.495*(o.scale??1);
  const sq=o.sq||0,tt=1-sq,w=Math.sin(tt*Math.PI*3)*sq*.28;
  const sx=1+w,sy=1-w;
  ctx.save();ctx.translate(x,y+r*(1-sy));ctx.scale(sx,sy);
  if(!o.faceOnly){
    if(o.glow){ctx.shadowColor='#fff';ctx.shadowBlur=S*.2}
    const gr=ctx.createRadialGradient(-r*.3,-r*.35,r*.1,0,0,r*1.05);
    gr.addColorStop(0,o.flash?'#fff':k.l);gr.addColorStop(.55,o.flash?'#fff':k.b);gr.addColorStop(1,k.d);
    ctx.fillStyle=gr;ctx.beginPath();ctx.ellipse(0,0,r,r*.96,0,0,7);ctx.fill();ctx.shadowBlur=0;
  }
  if(!o.faceOnly||o.gloss){ctx.fillStyle='rgba(255,255,255,.75)';ctx.beginPath();ctx.ellipse(-r*.38,-r*.45,r*.22,r*.13,-.6,0,7);ctx.fill()}
  if(!o.noFace){
    ctx.fillStyle='#24122e';ctx.strokeStyle='#24122e';ctx.lineWidth=r*.06;ctx.lineCap='round';
    if(c===GARB){
      for(const ex of[-.27,.27]){ctx.beginPath();ctx.moveTo(ex*r-r*.1,-r*.08);ctx.lineTo(ex*r+r*.1,r*.04);ctx.moveTo(ex*r+r*.1,-r*.08);ctx.lineTo(ex*r-r*.1,r*.04);ctx.stroke()}
      ctx.beginPath();ctx.moveTo(-r*.15,r*.32);ctx.quadraticCurveTo(-r*.07,r*.24,0,r*.32);ctx.quadraticCurveTo(r*.07,r*.4,r*.15,r*.32);ctx.stroke();
    }else{
      const blink=((performance.now()/1000+x*.0031+y*.0009)%4)<.12;
      for(const ex of[-.27,.27]){ctx.beginPath();ctx.ellipse(ex*r,-.02*r,r*.09,blink?r*.02:r*.14,0,0,7);ctx.fill()}
      ctx.beginPath();if(o.worried)ctx.arc(0,r*.38,r*.1,3.6,5.8);else ctx.arc(0,r*.2,r*.12,.3,2.84);ctx.stroke();
      ctx.fillStyle='rgba(255,90,140,.35)';for(const ex of[-.5,.5]){ctx.beginPath();ctx.ellipse(ex*r,r*.2,r*.12,r*.07,0,0,7);ctx.fill()}
    }
  }
  ctx.restore();
}
function drawCells(g,grid,popT,danger){
  const ok=(x,y)=>{const c=y>=1&&grid[y]?.[x];return c&&!c.oy&&!c.pop&&c.c!==GARB?c:null};
  const L=(x,y,dx,dy)=>{const a=ok(x,y),b=ok(x+dx,y+dy);return!!(a&&b&&a.c===b.c)};
  const comp=Array.from({length:R},()=>Array(C).fill(-1)),groups=[];
  for(let y=1;y<R;y++)for(let x=0;x<C;x++){
    if(comp[y][x]>=0||!ok(x,y))continue;
    const id=groups.length,st=[[x,y]],cells=[];comp[y][x]=id;
    while(st.length){const[px,py]=st.pop();cells.push([px,py]);
      for(let k=0;k<4;k++){const qx=px+DX[k],qy=py+DY[k];if(qy>=0&&qy<R&&qx>=0&&qx<C&&comp[qy][qx]<0&&L(px,py,DX[k],DY[k])){comp[qy][qx]=id;st.push([qx,qy])}}}
    groups.push(cells);
  }
  const m=S*.005,rr=S*.44,h0=S*.42,hw=S*.32;
  const shape=(x,y,e)=>{
    const x0=x*S+m-e,y0=(y-1)*S+m-e,w=S-2*(m-e);
    g.beginPath();g.roundRect(x0,y0,w,w,rr+e);g.fill();
    const cx=(x+.5)*S,cy=(y-.5)*S,a0=h0+e,c=2*(hw+e)-a0,L2=S*.42;
    if(L(x,y,1,0)){const bx=(x+1)*S;
      g.beginPath();g.moveTo(bx-L2,cy-a0);g.quadraticCurveTo(bx,cy-c,bx+L2,cy-a0);g.lineTo(bx+L2,cy+a0);g.quadraticCurveTo(bx,cy+c,bx-L2,cy+a0);g.closePath();g.fill()}
    if(L(x,y,0,1)){const by=y*S;
      g.beginPath();g.moveTo(cx-a0,by-L2);g.quadraticCurveTo(cx-c,by,cx-a0,by+L2);g.lineTo(cx+a0,by+L2);g.quadraticCurveTo(cx+c,by,cx+a0,by-L2);g.closePath();g.fill()}
    if(L(x,y,1,0)&&L(x,y,0,1)&&L(x+1,y,0,1)&&L(x,y+1,1,0)){g.beginPath();g.arc((x+1)*S,y*S,S*.3+e,0,7);g.fill()}
  };
  for(const cells of groups){
    if(cells.length<2)continue;
    const k=COL[grid[cells[0][1]][cells[0][0]].c];
    let top=1e9,bot=-1e9;for(const[,y]of cells){top=Math.min(top,(y-1)*S);bot=Math.max(bot,y*S)}
    g.fillStyle=k.d;for(const[x,y]of cells)shape(x,y,S*.035);
    const gr=g.createLinearGradient(0,top,0,bot);
    gr.addColorStop(0,k.l);gr.addColorStop(Math.min(.45,S*.45/(bot-top)),k.b);gr.addColorStop(Math.max(.55,1-S*.35/(bot-top)),k.b);gr.addColorStop(1,k.d);
    g.fillStyle=gr;for(const[x,y]of cells)shape(x,y,0);
  }
  for(let y=0;y<R;y++)for(let x=0;x<C;x++){
    const c=grid[y][x];if(!c)continue;
    const py=(y+c.oy-.5)*S;if(py<-S/2)continue;
    const o={sq:c.sq,worried:danger};
    if(c.pop){const t=popT/520;o.flash=Math.floor(t*10)%2===0&&t<.6;o.scale=t<.6?1+.08*Math.sin(t*30):Math.max(0,1-(t-.6)/.4)*1.15}
    const gi=comp[y][x];
    if(gi>=0&&groups[gi].length>1){o.faceOnly=1;o.gloss=!L(x,y,0,-1)&&!L(x,y,-1,0)}
    blob(g,(x+.5)*S,py,c.c,o);
  }
}

// ---- boards, layout, flow ----
const KEY_L={KeyA:'L',KeyD:'R',KeyS:'D',KeyW:'RR',KeyQ:'RL',Space:'H'};
const KEY_R={ArrowLeft:'L',ArrowRight:'R',ArrowDown:'D',ArrowUp:'RR',Period:'RL',Slash:'RL',Enter:'H',NumpadEnter:'H'};
const KEY_ALL={...KEY_L,...KEY_R,KeyZ:'RL',KeyX:'RR',Space:'H'};
function build(){
  const host=$('boards');host.innerHTML='';
  const n=setup.n;
  boards=[];
  for(let i=0;i<n;i++){
    const el=document.createElement('div');el.className='pl';
    el.innerHTML='<div class="ph"><b class="nm"></b><span class="sc">0</span></div><div class="gar"></div><div class="pb"><div class="well"><canvas class="cv"></canvas><div class="bov" hidden></div></div><canvas class="nx"></canvas></div>';
    host.appendChild(el);
    boards.push(new Board(i,i===0?'h':setup.slots[i],el));
  }
  const humans=boards.filter(b=>b.human);
  humans.forEach((b,k)=>{
    if(humans.length===1)b.keys=KEY_ALL;else if(k===0)b.keys=KEY_L;else if(k===1)b.keys=KEY_R;else b.pad=k-2;
  });
  boards.forEach(b=>{
    const lab=b.human?(b.keys===KEY_ALL?'':b.keys===KEY_L?'（WASD）':b.keys===KEY_R?'（矢印）':'（パッド'+(b.pad+1)+'）'):'CPU '+CPU_NAME[b.cpu];
    b.el.querySelector('.nm').textContent=(n>1?'P'+(b.i+1)+' ':'')+lab||'スコア';
    if(n===1)b.el.querySelector('.nm').textContent='スコア';
  });
  document.body.classList.toggle('multi',n>1);
  layout();
}
function layout(){
  const n=boards.length||1,narrow=innerWidth<760,dpr=Math.min(2,devicePixelRatio||1);
  const cols=narrow&&n>2?2:n,rows=Math.ceil(n/cols);
  const sideW=narrow?0:190;
  const availW=Math.min(innerWidth-32,1500)-sideW-28;
  const perW=(availW-(cols-1)*12)/cols;
  const capH=(innerHeight-(narrow?(n>1?150:300):(n>1?170:230)))/rows-(n>1?54:44);
  let h=Math.min(capH,(perW-8)/.72);h=Math.max(150,Math.floor(h/12)*12);
  $('boards').style.gridTemplateColumns='repeat('+cols+',auto)';
  for(const b of boards){
    b.cv.style.height=h+'px';b.cv.style.width=h/2+'px';
    b.nx.style.width=Math.round(h*.2)+'px';b.nx.style.height=Math.round(h*.54)+'px';
    b.S=Math.round(h*dpr/12);b.cv.width=6*b.S;b.cv.height=12*b.S;
    b.nx.width=Math.round(h*.2*dpr);b.nx.height=Math.round(h*.54*dpr);
    b.el.style.width=(h/2+h*.2+8)+'px';
  }
}
addEventListener('resize',layout);

function start(){
  try{
    if(!ac){ac=new (window.AudioContext||window.webkitAudioContext)();sfx=ac.createGain();sfx.gain.value=1;sfx.connect(ac.destination);Music.init(ac)}
    ac.resume();
  }catch(e){}
  build();
  if(bgMode==='rand'){theme=Math.floor(Math.random()*BG.list.length);$('bgsel').value='rand'}
  pairs=[];elapsed=0;paused=false;running=true;
  boards.forEach(b=>b.reset());
  $('ov').hidden=true;$('pz').textContent='一時停止';
  Music.start();
}
function checkEnd(){
  if(!running)return;
  const alive=boards.filter(b=>b.alive);
  if(boards.length===1){
    if(alive.length)return;
    running=false;const b=boards[0];
    if(b.score>hi){hi=b.score;store.set('jelly-hi',hi)}
    showResult('ゲームオーバー','スコア '+b.score.toLocaleString()+'　さいだい '+b.maxChain+' 連鎖');
    updSide();return;
  }
  if(alive.length>1)return;
  running=false;
  const w=alive[0];
  if(w){w.ovEl.textContent='かち！';w.ovEl.hidden=false;w.phase='idle';w.cur=null}
  setTimeout(()=>showResult(w?'P'+(w.i+1)+' のかち！':'ひきわけ',w?(w.human?'おめでとう！':'CPU '+CPU_NAME[w.cpu]+' のかち'):''),900);
}
function showResult(t,p){
  $('setup').hidden=true;$('result').hidden=false;$('rt').textContent=t;$('rp').textContent=p;$('ov').hidden=false;
}
function showSetup(){
  running=false;paused=false;$('result').hidden=true;$('setup').hidden=false;$('ov').hidden=false;renderSetup();
}
function pause(){
  if(!running)return;
  paused=!paused;
  $('pz').textContent=paused?'つづける':'一時停止';
  $('pov').hidden=!paused;
  try{paused?ac.suspend():ac.resume()}catch(e){}
}
function updSide(){
  const b=boards[0];
  $('mc').textContent=b?b.maxChain||0:0;
  $('hs').textContent=Math.max(hi,boards.length===1&&b?b.score:0).toLocaleString();
}

// ---- setup screen ----
function renderSetup(){
  document.querySelectorAll('#np button').forEach(b=>b.setAttribute('aria-pressed',+b.dataset.n===setup.n));
  const host=$('slots');host.innerHTML='';
  for(let i=1;i<setup.n;i++){
    const row=document.createElement('label');row.className='slot';
    row.innerHTML='<span>P'+(i+1)+'</span><select data-i="'+i+'"><option value="h">にんげん</option><option value="c0">CPU よわい</option><option value="c1">CPU ふつう</option><option value="c2">CPU つよい</option></select>';
    row.querySelector('select').value=setup.slots[i];
    host.appendChild(row);
  }
  const hs=[0,...setup.slots.slice(1,setup.n).map((s,i)=>s==='h'?i+1:-1).filter(i=>i>0)];
  $('ctl').textContent=hs.length===1?'操作：←→ 移動 ／ ↓ はやく ／ ↑・X 右回転 ／ Z 左回転 ／ スペース 一気に落とす':
    hs.map((p,k)=>'P'+(p+1)+'：'+(k===0?'A D 移動・S はやく・W Q 回転・スペース 一気':k===1?'←→ 移動・↓ はやく・↑ . 回転・Enter 一気':'ゲームパッド'+(k-1))).join('　');
}
$('np').addEventListener('click',e=>{const b=e.target.closest('button');if(!b)return;setup.n=+b.dataset.n;store.set('jelly-n',setup.n);renderSetup();build()});
$('slots').addEventListener('change',e=>{const s=e.target;setup.slots[+s.dataset.i]=s.value;store.set('jelly-slots',JSON.stringify(setup.slots));renderSetup();build()});
$('go').addEventListener('click',start);
$('again').addEventListener('click',start);
$('back').addEventListener('click',showSetup);
$('pz').addEventListener('click',pause);
$('resume').addEventListener('click',pause);
$('menu').addEventListener('click',showSetup);

// side panel: background, BGM, volume
const bs=$('bgsel');
bs.innerHTML=BG.list.map((n,i)=>'<option value="'+i+'">'+n+'</option>').join('')+'<option value="rand">ゲームごとにランダム</option>';
bs.value=bgMode==='rand'?'rand':theme;
bs.addEventListener('change',()=>{if(bs.value==='rand'){bgMode='rand';theme=Math.floor(Math.random()*BG.list.length)}else{bgMode='fixed';theme=+bs.value;store.set('jelly-bg',theme)}store.set('jelly-bgmode',bgMode)});
const ms=$('bgm');
ms.innerHTML='<option value="seq">全曲じゅんばん</option>'+Music.SONGS.map((s,i)=>{const t=Math.round(Music.songLength(i));return'<option value="'+i+'">'+(i+1)+'. '+s.name+'（'+Math.floor(t/60)+':'+String(t%60).padStart(2,'0')+'）</option>'}).join('')+'<option value="off">なし</option>';
ms.value=store.get('jelly-bgm','seq');
Music.onSong=t=>{$('now').textContent=t};
Music.setMode(ms.value);
ms.addEventListener('change',()=>{store.set('jelly-bgm',ms.value);Music.setMode(ms.value)});
const vol=$('vol');vol.value=store.get('jelly-vol',.6);Music.setVol(+vol.value);
vol.addEventListener('input',()=>{Music.setVol(+vol.value);store.set('jelly-vol',vol.value)});

// ---- input ----
addEventListener('keydown',e=>{
  if(e.target.tagName==='SELECT'||e.target.tagName==='INPUT')return;
  if(e.code==='KeyP'||e.code==='Escape'){pause();return}
  if(!running){if(e.code==='Enter'&&!$('ov').hidden&&!$('setup').hidden)start();return}
  for(const b of boards){const a=b.keys&&b.keys[e.code];if(a){e.preventDefault();b.input(a,e.repeat)}}
});
addEventListener('keyup',e=>{for(const b of boards)if(b.keys&&b.keys[e.code]==='D')b.soft=false});
function pollPads(dt){
  let pads=[];try{pads=navigator.getGamepads?navigator.getGamepads():[]}catch(e){return}
  for(const b of boards){
    if(b.pad==null)continue;const p=pads[b.pad];if(!p)continue;
    const bt=i=>!!(p.buttons[i]&&p.buttons[i].pressed),ax=p.axes||[];
    const st={L:bt(14)||ax[0]<-.5,R:bt(15)||ax[0]>.5,D:bt(13)||ax[1]>.5,H:bt(12)||bt(3),RR:bt(0),RL:bt(1)||bt(2)};
    for(const k in st){
      const prev=b.padPrev[k];
      if(st[k]&&!prev){b.input(k,false);b.padRep[k]=200}
      else if(st[k]&&(k==='L'||k==='R')){b.padRep[k]-=dt;if(b.padRep[k]<=0){b.input(k,true);b.padRep[k]=70}}
      if(k==='D'&&!st[k]&&prev)b.soft=false;
      b.padPrev[k]=st[k];
    }
  }
}
function hold(id,a,rep){
  const el=$(id);let t=null;
  const me=()=>boards.find(b=>b.human);
  const stop=()=>{clearTimeout(t);clearInterval(t);t=null;if(a==='D'){const b=me();if(b)b.soft=false}};
  el.addEventListener('pointerdown',e=>{e.preventDefault();const b=me();if(!b)return;b.input(a,false);if(rep)t=setTimeout(()=>{t=setInterval(()=>b.input(a,true),70)},200)});
  ['pointerup','pointerleave','pointercancel'].forEach(ev=>el.addEventListener(ev,stop));
}
hold('bl','L',true);hold('br','R',true);hold('bd','D',false);hold('bz','RL',false);hold('bx','RR',false);
$('boards').addEventListener('pointerdown',e=>{if(e.target.classList.contains('cv')&&running){const b=boards.find(b=>b.human);if(b&&b.cv===e.target){e.preventDefault();b.input('RR',false)}}});

let last=performance.now(),sideT=0;
function frame(now){
  const dt=Math.min(50,now-last);last=now;
  if(running&&!paused){elapsed+=dt;pollPads(dt);for(const b of boards)if(b.alive)b.update(dt)}
  else if(!paused)for(const b of boards)if(!b.alive||b.phase==='idle'){b.parts.length&&b.update(dt)}
  for(const b of boards)b.draw(now);
  if((sideT+=dt)>200){sideT=0;updSide()}
  requestAnimationFrame(frame);
}
build();renderSetup();updSide();
requestAnimationFrame(frame);
}
