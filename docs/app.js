'use strict';
const $ = id => document.getElementById(id);
$('about').onclick = () => document.querySelector('dialog').showModal();
if (typeof profiles === 'undefined' || profiles.length !== 10000) {
  $('error').hidden = false;
  document.querySelector('.workspace').hidden = true;
} else {
  start();
}

function start() {
  const traits = ['Openness','Conscientiousness','Extraversion','Agreeableness','Neuroticism'];
  const colors = ['#abbcc7','#ffab5c','#d4a0ff','#ffe771','#ff8276','#87b8ff',
    '#ec92ce','#b4dc75','#76dfec','#baabff','#43dbc0'];
  const fmt = n => n.toLocaleString('en-US');
  const label = i => i ? 'Cluster ' + i : 'Unassigned';
  const cloud = $('cloud'), lines = $('lines'), scene = $('scene');
  const points = profiles.map(([group,x,y,z,...scores]) =>
    ({group,x,y,z,values:scores.map(s=>s/100)}));
  // Linear interpolation between consecutive order statistics.
  function quantile(a,p) {
    const pos = (a.length-1)*p, k = Math.floor(pos);
    return a[k] + (a[Math.ceil(pos)]-a[k])*(pos-k);
  }
  const groups = colors.map((color,id) => {
    const items = points.filter(p => p.group === id);
    const stats = traits.map((name,j)=>{
      const v = items.map(p=>p.values[j]).sort((a,b)=>a-b);
      return {name, mean:v.reduce((s,n)=>s+n,0)/v.length, low:quantile(v,.1), high:quantile(v,.9)};
    });
    return {id,color,items,stats};
  });
  let selected = 10, range = false, yaw, pitch, zoom, targets = [], drag;
  // The 3D point in the middle of a zoomed-in map. Null keeps the whole cloud centred.
  let focus = null, view;
  const buttons = [...groups.slice(1),groups[0]].map(g=>{
    const button = document.createElement('button');
    button.style.setProperty('--color',g.color);
    button.innerHTML = '<i></i>'+(g.id || 'Unassigned');
    button.setAttribute('aria-label',label(g.id)+', '+fmt(g.items.length)+' profiles');
    button.onclick = ()=>choose(g.id);
    button.dataset.group = g.id;
    $('groups').append(button);
    return button;
  });

  function setup(canvas) {
    const w=canvas.clientWidth, h=canvas.clientHeight, ratio=Math.min(devicePixelRatio,2);
    const ctx=canvas.getContext('2d');
    if(canvas.width!==Math.round(w*ratio)||canvas.height!==Math.round(h*ratio)) {
      canvas.width=Math.round(w*ratio);
      canvas.height=Math.round(h*ratio);
    }
    ctx.setTransform(canvas.width/w,0,0,canvas.height/h,0,0);
    ctx.clearRect(0,0,w,h);
    return {ctx,w,h};
  }
  function dot(ctx,x,y,r,color) {
    ctx.fillStyle=color;
    ctx.beginPath(); ctx.arc(x,y,r,0,Math.PI*2); ctx.fill();
  }
  // Screen axes (right, down, towards the viewer) in the coordinates of the data.
  function axes() {
    const cy=Math.cos(yaw), sy=Math.sin(yaw), cp=Math.cos(pitch), sp=Math.sin(pitch);
    return [[cy,0,-sy],[sp*sy,-cp,sp*cy],[cp*sy,sp,cp*cy]];
  }
  const along=(a,b)=>a[0]*b[0]+a[1]*b[1]+a[2]*b[2];
  function drawMap() {
    const {ctx,w,h}=setup(cloud);
    const [right,down,near]=axes();
    // Orthographic projection. Keep the same scale for all three UMAP coordinates.
    let x0=Infinity,x1=-Infinity,y0=Infinity,y1=-Infinity;
    for(const p of points) {
      const at=[p.x,p.y,p.z];
      p.u=along(at,right); p.v=along(at,down); p.depth=along(at,near);
      x0=Math.min(x0,p.u); x1=Math.max(x1,p.u);
      y0=Math.min(y0,p.v); y1=Math.max(y1,p.v);
    }
    const scale=zoom*Math.min((w-48)/(x1-x0),(h-28)/(y1-y0));
    const size=Math.max(.72,Math.min(w/560,h/375,1.3))*Math.sqrt(zoom);
    const home=[(x1+x0)/2,(y1+y0)/2];
    const mid=focus?[along(focus,right),along(focus,down)]:home;
    view={w,h,scale,home,mid,box:[x0,x1,y0,y1]};
    for(const p of points) {
      p.sx=(p.u-mid[0])*scale+w/2;
      p.sy=(p.v-mid[1])*scale+h/2;
    }
    const sorted=points.filter(p=>p.group || $('noise').checked).sort((a,b)=>a.depth-b.depth);
    targets=[];
    // Keep assigned dots visible against the background of unassigned observations.
    for(const assigned of [false,true]) {
      for(const p of sorted) {
        if(!!p.group!==assigned) continue;
        if(p.sx<-20||p.sx>w+20||p.sy<-20||p.sy>h+20) continue;
        const chosen=p.group===selected;
        ctx.globalAlpha=chosen ? .94 : assigned ? .78 : .37;
        const r=size*(chosen?2.45:assigned?2.1:1.55)*Math.max(.7,1+p.depth*.048);
        dot(ctx,p.sx,p.sy,r,colors[p.group]);
        targets.push({x:p.sx,y:p.sy,id:p.group,r});
      }
    }
    ctx.globalAlpha=1;
    const badges=[];
    for(const g of groups.slice(1)) {
      let x=0,y=0;
      for(const p of g.items) {x+=p.sx; y+=p.sy}
      x/=g.items.length; y/=g.items.length;
      if(x<12||x>w-12||y<12||y>h-12) continue;
      if(badges.some(b=>Math.hypot(b.x-x,b.y-y)<27) && g.id!==selected) continue;
      const r=selected===g.id?14:11;
      dot(ctx,x,y,r,selected===g.id?g.color:'#102633');
      ctx.strokeStyle=selected===g.id?'#fff':g.color; ctx.lineWidth=1.5;ctx.stroke();
      ctx.fillStyle=selected===g.id?'#102633':'#fff';ctx.font='bold 12px Arial';
      ctx.textAlign='center';ctx.textBaseline='middle';ctx.fillText(String(g.id),x,y+.5);
      badges.push({x,y,id:g.id,r});
    }
    targets.push(...badges);
  }
  function drawChart() {
    const {ctx,w,h}=setup(lines), g=groups[selected], labels=$('labels');
    labels.replaceChildren();
    ctx.font=getComputedStyle(labels).fontSize+' "Segoe UI", Arial';
    const left=Math.ceil(ctx.measureText('Conscientiousness').width)+11, right=w-44;
    const X=n=>left+n*(right-left)/100, Y=j=>19+j*(h-62)/4;
    function text(t,cls,x,y){
      const el=document.createElement('span');
      el.textContent=t;el.className=cls;
      if(x!==null) el.style.left=x+'px';
      el.style.top=y+'px';labels.append(el);
    }
    function segment(x,y,x2,y2,c,l) {
      ctx.strokeStyle=c;ctx.lineWidth=l;ctx.beginPath();ctx.moveTo(x,y);ctx.lineTo(x2,y2);ctx.stroke();
    }
    for(const t of [0,25,50,75,100]){
      ctx.setLineDash(t===50?[4,4]:[]);
      segment(X(t),Y(0)-8,X(t),Y(4)+8,t===50?'#81959c':'#dce4e4',1);
      if(t%50===0||right-left>145) text(t,'tick',X(t),h-16);
    }
    ctx.setLineDash([]);
    g.stats.forEach((s,j)=>{
      text(s.name,'trait',0,Y(j));text(s.mean.toFixed(1),'value',null,Y(j));
      segment(left,Y(j),right,Y(j),'#dbe3e2',1);
    });
    function profile(v,c,l) {
      ctx.strokeStyle=c;ctx.lineWidth=l;ctx.beginPath();
      v.forEach((n,j)=>ctx.lineTo(X(n),Y(j)));ctx.stroke();
    }
    if(range){
      ctx.lineCap='round';
      g.stats.forEach((s,i)=>segment(X(s.low),Y(i),X(s.high),Y(i),'#a6dcd2',10));
      ctx.lineCap='butt';
    } else {
      ctx.globalAlpha=Math.min(.18,1.7/Math.sqrt(g.items.length));
      for(const p of g.items) profile(p.values,'#617e89',.75);
      ctx.globalAlpha=1;
    }
    const means=g.stats.map(s=>s.mean);
    ctx.lineJoin='round';
    profile(means,'#ffffff',6);profile(means,'#076b62',3);
    means.forEach((n,i)=>{dot(ctx,X(n),Y(i),6,'white');dot(ctx,X(n),Y(i),4.4,'#076b62')});
  }
  function choose(id) {
    selected=id;
    if(!id) $('noise').checked=true;
    for(const b of buttons) b.setAttribute('aria-pressed',+b.dataset.group===id);
    const g=groups[id], n=g.items.length;
    $('dot').style.setProperty('--color',g.color);
    $('groupName').textContent=label(id);
    $('count').textContent=fmt(n)+' profiles · '+(n*100/points.length).toFixed(1)+'% of the sample';
    const wide=g.stats.reduce((a,b)=>b.high-b.low>a.high-a.low?b:a);
    $('finding').innerHTML=id
      ? '<strong>'+wide.name+'</strong> has the widest middle 80% in this cluster, spanning percentiles '+wide.low.toFixed(1)+' to '+wide.high.toFixed(1)+'.'
      : 'These profiles fall outside all ten clusters. The average here describes a mix of people with no shared cluster.';
    $('tip').hidden=true;
    drawMap();drawChart();
  }
  for(const name of ['individual','range']) $(name).onclick=()=>{
    range=name==='range';
    $('individual').setAttribute('aria-pressed',!range);
    $('range').setAttribute('aria-pressed',range);
    $('context').textContent=range?'Middle 80%':'Individual profile';
    $('context').classList.toggle('band',range);
    drawChart();
  };
  $('noise').onchange=()=>{if(!$('noise').checked && !selected)choose(10);else drawMap()};
  let frame=0;
  function redraw(){if(!frame)frame=requestAnimationFrame(()=>{frame=0;drawMap()})}
  function reset(){yaw=.27;pitch=-.90;zoom=1;focus=null;drawMap()}
  // Zooming in keeps the spot at x, y in place. Zooming out drifts back to the whole cloud.
  function zoomBy(f,x=view.w/2,y=view.h/2) {
    const old=zoom, {home,mid,scale,box}=view;
    zoom=Math.max(.65,Math.min(12,zoom*f));
    if(zoom<=1) focus=null;
    else {
      const [right,down,near]=axes(), next=scale*zoom/old;
      let u,v;
      if(zoom>old) {
        u=mid[0]+(x-view.w/2)*(1/scale-1/next);
        v=mid[1]+(y-view.h/2)*(1/scale-1/next);
      } else {
        const left=(zoom-1)/(old-1);
        u=home[0]+(mid[0]-home[0])*left;
        v=home[1]+(mid[1]-home[1])*left;
      }
      u=Math.max(box[0],Math.min(box[1],u));
      v=Math.max(box[2],Math.min(box[3],v));
      const d=focus?along(focus,near):0;
      focus=[0,1,2].map(i=>u*right[i]+v*down[i]+d*near[i]);
      view.mid=[u,v];
    }
    view.scale=scale*zoom/old;
    $('tip').hidden=true;
    redraw();
  }
  // Rotate a zoomed-in map around the dots in the middle so that they stay in view.
  function pivot() {
    if(!focus) return;
    const near=axes()[2], reach=Math.min(view.w,view.h)/4;
    let sum=0,n=0;
    for(const p of points) if(Math.hypot(p.sx-view.w/2,p.sy-view.h/2)<reach){sum+=p.depth;n++}
    if(!n) return;
    const shift=sum/n-along(focus,near);
    focus=focus.map((c,i)=>c+shift*near[i]);
  }
  $('home').onclick=reset;
  $('plus').onclick=()=>zoomBy(1.2);
  $('minus').onclick=()=>zoomBy(1/1.2);
  cloud.onkeydown=e=>{
    const action={ArrowLeft:()=>yaw-=.15,ArrowRight:()=>yaw+=.15,
      ArrowUp:()=>pitch+=.15,ArrowDown:()=>pitch-=.15,
      '+':()=>zoomBy(1.2),'=':()=>zoomBy(1.2),'-':()=>zoomBy(1/1.2),Home:reset}[e.key];
    if(action){e.preventDefault();if(e.key.startsWith('Arrow'))pivot();action();drawMap()}
  };
  function hit(x,y){
    let best=null, nearest=9;
    for(let i=targets.length-1;i>=0;i--){
      const t=targets[i],d=Math.hypot(x-t.x,y-t.y);
      if(d<t.r) return t;
      if(d<nearest){nearest=d;best=t}
    }
    return best;
  }
  cloud.onpointerdown=e=>{
    if(drag||e.button!==0)return;
    $('tip').hidden=true;
    cloud.setPointerCapture(e.pointerId);
    pivot();
    drag={id:e.pointerId,x:e.clientX,y:e.clientY,yaw,pitch,moved:false};
    cloud.style.cursor='grabbing';
  };
  cloud.onpointermove=e=>{
    if(drag) {
      if(drag.id!==e.pointerId)return;
      const dx=e.clientX-drag.x,dy=e.clientY-drag.y;
      if(Math.hypot(dx,dy)>4)drag.moved=true;
      if(drag.moved) {
        yaw=drag.yaw+dx*.009;pitch=drag.pitch+dy*.009;
        redraw();
      }
    } else if(e.pointerType!=='touch') {
      const t=hit(e.offsetX,e.offsetY), tip=$('tip');
      cloud.style.cursor=t?'pointer':'grab';
      tip.hidden=!t;
      if(t){
        tip.textContent=label(t.id)+' · '+fmt(groups[t.id].items.length)+' profiles';
        tip.style.left=Math.max(2,Math.min(e.offsetX+12,scene.clientWidth-tip.offsetWidth-2))+'px';
        tip.style.top=Math.max(0,e.offsetY-42)+'px';
      }
    }
  };
  cloud.onpointerleave=()=>{$('tip').hidden=true};
  cloud.onpointerup=e=>{
    if(!drag||drag.id!==e.pointerId)return;
    if(!drag.moved){
      const t=hit(e.offsetX,e.offsetY);
      if(t)choose(t.id);
    }
    drag=null;cloud.style.cursor='grab';
  };
  cloud.onlostpointercapture=cloud.onpointercancel=()=>{drag=null};
  // The wheel zooms at the cursor. From the whole cloud, scrolling down moves the page on.
  let wheeled=0;
  cloud.addEventListener('wheel',e=>{
    if(!e.deltaY)return;
    const pinch=e.ctrlKey||e.metaKey, out=e.deltaY>0&&zoom<=1;
    const same=e.timeStamp-wheeled<300; // still the gesture that was zooming out
    if(out&&!pinch&&!same)return;
    e.preventDefault();
    wheeled=e.timeStamp;
    if(out)return;
    const delta=e.deltaY*(e.deltaMode?33:1)*(pinch?6:1);
    let f=Math.exp(-Math.max(-120,Math.min(120,delta))*.0016);
    if(zoom>1)f=Math.max(f,1/zoom);
    zoomBy(f,e.offsetX,e.offsetY);
  },{passive:false});
  if(matchMedia('(pointer:coarse)').matches)$('hint').textContent='Swipe sideways to rotate. Select a dot or a group below.';
  reset();choose(selected);
  const resize=new ResizeObserver(()=>{drawMap();drawChart()});
  resize.observe(scene);resize.observe($('graph'));
}
