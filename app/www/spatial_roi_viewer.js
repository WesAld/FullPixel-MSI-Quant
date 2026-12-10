(function(){

'use strict';

const viewers=new Map();

function color(s){if(/^cluster:[0-9]+$/.test(s)){const p=["#929EAD","#D5AD43","#7966B8","#348EB9","#409C80","#B9658C","#77833D","#93744D"];return p[(Number(s.split(":")[1])-1+p.length)%p.length];}let h=0;for(const c of String(s))h=(h*31+c.charCodeAt(0))>>>0;return `hsl(${(h*137.507764)%360},58%,48%)`;}

function drawLabel(ctx,label,x,y,width,lineHeight){
 const lines=[''];for(const word of String(label).split(' ')){let n=lines.length-1;
 if(ctx.measureText(lines[n]?(lines[n]+' '+word):word).width<=width){lines[n]+=lines[n]?' '+word:word;continue;}
 if(lines[n])lines.push('');for(const ch of word){n=lines.length-1;if(ctx.measureText(lines[n]+ch).width>width&&lines[n])lines.push(ch);else lines[n]+=ch;}}
 const old=ctx.textAlign;ctx.textAlign='center';lines.forEach((line,k)=>ctx.fillText(line,x,y+(k-(lines.length-1)/2)*lineHeight));ctx.textAlign=old;
}

function attach(el){

 if(viewers.has(el.id))return viewers.get(el.id);

 const canvases=[...el.querySelectorAll('canvas')],hover=el.querySelector('.fpq-roi-hover'),legend=el.querySelector('.roi-legend');

 const state={data:null,zoom:1,px:0,py:0,drag:null,lookup:new Map(),rasters:[],panMode:false,moved:false,showAnchorsBoth:false};

 const transform=c=>{const d=state.data;return {s:Math.min((c.width-100)/d.width,(c.height-100)/d.height)*state.zoom,ox:60+state.px,oy:35+state.py};};

 function draw(){el.dataset.anchorsAssigned=String(state.showAnchorsBoth);if(!state.data)return;const d=state.data;canvases.forEach((c,j)=>{const ctx=c.getContext('2d'),t=transform(c);ctx.clearRect(0,0,c.width,c.height);ctx.imageSmoothingEnabled=false;

  ctx.save();ctx.beginPath();ctx.rect(50,25,c.width-65,c.height-70);ctx.clip();ctx.drawImage(state.rasters[j],t.ox,t.oy,d.width*t.s,d.height*t.s);

  ctx.font='16px Segoe UI';for(const a of (j===0||state.showAnchorsBoth?d.anchors||[]:[])){const x=(a.edited_bounds?(a.x_min+a.x_max)/2:(a.clicked_x??(a.x_min+a.x_max)/2)),y=(a.edited_bounds?(a.y_min+a.y_max)/2:(a.clicked_y??(a.y_min+a.y_max)/2));if(a.clicked_z!=null&&a.clicked_z!==d.z[0])continue;ctx.strokeStyle='#ffffff';ctx.lineWidth=2;ctx.setLineDash([5,4]);ctx.strokeRect(t.ox+(a.x_min-d.minx+.5)*t.s,t.oy+(a.y_min-d.miny+.5)*t.s,(a.x_max-a.x_min)*t.s,(a.y_max-a.y_min)*t.s);ctx.setLineDash([]);ctx.fillStyle='#102a56';if(j===0)drawLabel(ctx,d.region_names?.[a.region]||a.region,t.ox+(x-d.minx+.5)*t.s,t.oy+(y-d.miny+.5)*t.s,Math.max(75,Math.min((a.x_max-a.x_min)*t.s,(c.width-100)*.3)),18);}

  for(const b of d.boundaries||[]){ctx.strokeStyle='#bd3038';ctx.lineWidth=2;ctx.beginPath();if(b.axis==='x'){let x=t.ox+(b.value-d.minx+.5)*t.s;ctx.moveTo(x,t.oy);ctx.lineTo(x,t.oy+d.height*t.s);}else{let y=t.oy+(b.value-d.miny+.5)*t.s;ctx.moveTo(t.ox,y);ctx.lineTo(t.ox+d.width*t.s,y);}ctx.stroke();}if(j===1){const centroids=new Map();for(let i=0;i<d.region.length;i++){if(d.status[i]!=="assigned"||!d.region[i])continue;let a=centroids.get(d.region[i])||[0,0,0,Infinity,-Infinity];a[0]+=d.x[i];a[1]+=d.y[i];a[2]++;a[3]=Math.min(a[3],d.x[i]);a[4]=Math.max(a[4],d.x[i]);centroids.set(d.region[i],a);}ctx.font="bold 19px Segoe UI";ctx.textAlign="center";for(const [name,a]of centroids){ctx.fillStyle="#ffffff";drawLabel(ctx,d.region_names?.[name]||name,t.ox+(a[0]/a[2]-d.minx+.5)*t.s,t.oy+(a[1]/a[2]-d.miny+.5)*t.s,Math.max(70,(a[4]-a[3]+1)*t.s-12),21);}ctx.textAlign="left";}ctx.restore();

  ctx.fillStyle='#172b4d';ctx.font='16px Segoe UI';for(let n=0;n<=4;n++){let x=d.minx+n*(d.width-1)/4,y=d.miny+n*(d.height-1)/4,sx=t.ox+(x-d.minx+.5)*t.s,sy=t.oy+(y-d.miny+.5)*t.s;if(sx>=50&&sx<c.width-15)ctx.fillText(x.toFixed(0),sx,c.height-25);if(sy>=25&&sy<c.height-45)ctx.fillText(y.toFixed(0),4,sy+4);}ctx.fillText('Original acquisition x',Math.max(60,Math.min(c.width-190,t.ox+d.width*t.s/2-70)),c.height-4);ctx.fillText('y',8,18);

 });}

 function fit(){state.zoom=1;state.px=state.py=0;draw();}

 function load(data){hover.textContent="Hover to inspect current coordinates, cluster and region.";state.data=data;for(const key of ['x','y','z','index','cluster','region','status'])if(!Array.isArray(data[key]))data[key]=[data[key]];data.anchors=data.anchors||[];data.boundaries=data.boundaries||[];const nextKey=(data.acquisition_id||"")+"|"+data.z[0];if(nextKey!==state.acquisitionKey){state.zoom=1;state.px=state.py=0;state.acquisitionKey=nextKey;}data.minx=data.x.reduce((a,b)=>Math.min(a,b),Infinity);data.miny=data.y.reduce((a,b)=>Math.min(a,b),Infinity);data.width=data.x.reduce((a,b)=>Math.max(a,b),-Infinity)-data.minx+1;data.height=data.y.reduce((a,b)=>Math.max(a,b),-Infinity)-data.miny+1;

  if(data.width*data.height>10000000){hover.textContent='Sparse extent exceeds the viewer raster limit (10 million positions); no pixels were removed.';state.data=null;return;}

  const portrait=data.height>data.width;el.classList.toggle("geometry-portrait",portrait);el.classList.toggle("geometry-landscape",!portrait);const workspace=el.closest(".roi-workspace");if(workspace){workspace.classList.toggle("geometry-portrait",portrait);workspace.classList.toggle("geometry-landscape",!portrait);}canvases.forEach(c=>{c.width=portrait?300:1200;c.height=portrait?780:480;});state.lookup=new Map();state.rasters=[document.createElement('canvas'),document.createElement('canvas')];state.rasters.forEach(c=>{c.width=data.width;c.height=data.height;});

  const ctxt=state.rasters.map(c=>c.getContext('2d'));ctxt.forEach(c=>{c.fillStyle='#ffffff';c.fillRect(0,0,data.width,data.height);});

  for(let i=0;i<data.x.length;i++){let x=data.x[i]-data.minx,y=data.y[i]-data.miny;state.lookup.set(`${data.x[i]}|${data.y[i]}`,i);ctxt[0].fillStyle=color('cluster:'+data.cluster[i]);ctxt[0].fillRect(x,y,1,1);ctxt[1].fillStyle=data.status[i]==='ambiguous'?'#bd3038':data.status[i]==='assigned'&&data.region[i]?(data.region_colors?.[data.region[i]]||color('region:'+data.region[i])):data.status[i]==='detached_or_unassigned'?'#ead6a4':'#dce2e9';ctxt[1].fillRect(x,y,1,1);}

  legend.replaceChildren();for(const [prefix,values] of [['Cluster',[...new Set(data.cluster)]],['Region',[...new Set(data.region.filter((v,i)=>data.status[i]==='assigned'))].filter(Boolean)]])for(const v of values){const item=document.createElement('span');item.style.cssText='display:inline-block;margin:5px 12px 5px 0';const sw=document.createElement('span');sw.style.cssText=`display:inline-block;width:12px;height:12px;margin-right:5px;background:${(prefix==='Region'?(data.region_colors?.[v]||color('region:'+v)):color('cluster:'+v))}`;item.append(sw,document.createTextNode(prefix+' '+(prefix==='Region'?(data.region_names?.[v]||v):v)));legend.append(item);}

  const dimensions=document.createElement('div');dimensions.textContent=`${data.x.length} acquired pixels; grid extent ${data.width} × ${data.height}`+(data.pitch>0?`; verified/entered pitch ${data.pitch} µm; bounding pixel footprint ${data.width*data.pitch} × ${data.height*data.pitch} µm`:'; physical pitch unknown (pixel units only)');legend.append(dimensions);const statuses=document.createElement('span');statuses.textContent=' Red: ambiguous · sand: detached/unassigned · grey: unselected/boundary · white: not acquired';legend.append(statuses);draw();

 }

 function point(e,c){const r=c.getBoundingClientRect(),t=transform(c);const sx=(e.clientX-r.left)*c.width/r.width,sy=(e.clientY-r.top)*c.height/r.height;return {sx,sy,x:Math.floor((sx-t.ox)/t.s)+state.data.minx,y:Math.floor((sy-t.oy)/t.s)+state.data.miny};}

 canvases.forEach(c=>{

 c.addEventListener('pointermove',e=>{if(!state.data)return;const p=point(e,c);if(state.drag){state.moved=true;state.px+=p.sx-state.drag.x;state.py+=p.sy-state.drag.y;state.drag={x:p.sx,y:p.sy};draw();return;}const i=state.lookup.get(`${p.x}|${p.y}`);hover.textContent=i==null?`x ${p.x}, y ${p.y}: no acquired spectrum`:`x ${p.x}, y ${p.y}, z ${state.data.z[i]} · original spectrum ${state.data.index[i]} · cluster ${state.data.cluster[i]} · ${state.data.region_names?.[state.data.region[i]]||state.data.region[i]||state.data.status[i]}`;});

 c.addEventListener('pointerleave',()=>{if(!state.drag)hover.textContent='Hover to inspect current coordinates, cluster and region.';});

 c.addEventListener('pointerdown',e=>{if((e.shiftKey||state.panMode)&&state.data){state.moved=false;const p=point(e,c);state.drag={x:p.sx,y:p.sy};c.setPointerCapture(e.pointerId);}});c.addEventListener('pointerup',()=>{state.drag=null;});

 c.addEventListener('click',e=>{if(e.shiftKey||state.panMode||state.moved||!state.data){state.moved=false;return;}const p=point(e,c),i=state.lookup.get(`${p.x}|${p.y}`);if(i==null)return;el._roiInput={type:'click',x:p.x,y:p.y,z:state.data.z[i],spectrum_index_0based:state.data.index[i],nonce:Date.now()};el.dispatchEvent(new Event('roi-change'));});

 c.addEventListener('wheel',e=>{if(!state.data)return;e.preventDefault();const p=point(e,c),old=transform(c);let gx=(p.sx-old.ox)/old.s,gy=(p.sy-old.oy)/old.s;state.zoom=Math.max(.15,Math.min(30,state.zoom*(e.deltaY<0?1.15:1/1.15)));let t=transform(c);state.px=p.sx-60-gx*t.s;state.py=p.sy-35-gy*t.s;draw();},{passive:false});

 });

 function clear(){state.data=null;canvases.forEach(c=>c.getContext("2d").clearRect(0,0,c.width,c.height));legend.replaceChildren();hover.textContent="Import and validate the selected acquisition/SSC before assignment.";}

 function action(name){if(name==='fit')fit();else if(name==='pan'){state.panMode=!state.panMode;el.closest('.roi-workspace')?.querySelector('[data-roi-action="pan"]')?.setAttribute('aria-pressed',String(state.panMode));}else if(name==='expand'){const w=el.closest('.roi-workspace');w?.classList.toggle('roi-expanded');draw();}else if(name==='snapshot'){const a=document.createElement('a');a.href=canvases[1].toDataURL('image/png');a.download='Regional_Assignment_Viewer.png';a.click();const settings={show_anchors_both:state.showAnchorsBoth,original_map_anchors:true,assigned_map_anchors:state.showAnchorsBoth,zoom:state.zoom,pan_x:state.px,pan_y:state.py,acquisition_id:state.data?.acquisition_id,z:state.data?.z?.[0],region_names:state.data?.region_names,description:'Display only; no pixel membership changes'};const b=document.createElement('a');b.href=URL.createObjectURL(new Blob([JSON.stringify(settings,null,2)],{type:'application/json'}));b.download='Regional_Assignment_Viewer.settings.json';b.click();setTimeout(()=>URL.revokeObjectURL(b.href),1000);}else if(name==='zoom-in'||name==='zoom-out'){if(!state.data)return;let c=canvases[0],old=transform(c),sx=c.width/2,sy=c.height/2,gx=(sx-old.ox)/old.s,gy=(sy-old.oy)/old.s;state.zoom=Math.max(.15,Math.min(30,state.zoom*(name==='zoom-in'?1.25:1/1.25)));let t=transform(c);state.px=sx-60-gx*t.s;state.py=sy-35-gy*t.s;draw();}}
 const workspace=el.closest('.roi-workspace');workspace?.querySelectorAll('[data-roi-action]').forEach(b=>b.addEventListener('click',()=>action(b.dataset.roiAction)));
 const api={load,fit,clear,action,state,fitDisplay:draw};viewers.set(el.id,api);return api;

}

function init(){if(!window.Shiny||!window.jQuery)return setTimeout(init,50);if(window.__fpqRoiBinding)return;window.__fpqRoiBinding=true;document.addEventListener('change',e=>{const group=e.target.closest('.shiny-input-checkboxgroup');if(!e.isTrusted||!group||!group.id.endsWith('-clusters')||!group.closest('.fpq-roi-app'))return;const prefix=group.id.slice(0,-8);Shiny.setInputValue(prefix+'clusters_edit',{acquisition:document.getElementById(prefix+'acquisition').value,values:[...group.querySelectorAll('input:checked')].map(i=>i.value),nonce:Date.now()},{priority:'event'});});document.addEventListener('click',e=>{const exportButton=e.target.closest('button[id$="-export_excel"]');if(exportButton){exportButton.disabled=true;exportButton.textContent='Exporting workbook…';}const b=e.target.closest('[data-roi-input]');if(b&&b.closest('.fpq-roi-app'))Shiny.setInputValue(b.dataset.roiInput,{value:b.dataset.roiValue,nonce:Date.now()},{priority:'event'});});

 const binding=new Shiny.InputBinding();jQuery.extend(binding,{find:scope=>jQuery(scope).find('.fpq-roi-viewer'),getId:el=>el.id+'_event',initialize:el=>attach(el),getValue:el=>el._roiInput||null,subscribe:(el,callback)=>{el._roiListener=()=>callback(true);el.addEventListener('roi-change',el._roiListener);},unsubscribe:el=>el.removeEventListener('roi-change',el._roiListener)});Shiny.inputBindings.register(binding,'fpq.spatialROI');

 Shiny.addCustomMessageHandler('fpq-roi-export-finished',d=>{const b=document.getElementById(d.id);if(b){b.disabled=false;b.textContent='Export Excel workbook';}});Shiny.addCustomMessageHandler('fpq-roi-anchor-mode',d=>{const el=document.getElementById(d.id);if(el){el.classList.toggle('roi-anchor-active',!!d.active);el.querySelector('.roi-original').style.cursor=d.active?'crosshair':'';}});Shiny.addCustomMessageHandler('fpq-roi-view',d=>{const el=document.getElementById(d.id);if(el){const v=attach(el);v.state.showAnchorsBoth=!!d.show_anchors_both;v.fitDisplay();}});Shiny.addCustomMessageHandler('fpq-roi-data',d=>{const el=document.getElementById(d.id);if(el)attach(el).load(d);});Shiny.addCustomMessageHandler('fpq-roi-pan',d=>{const v=viewers.get(d.id);if(v){v.state.panMode=!!d.enabled;document.getElementById(d.id)?.closest('.roi-workspace')?.querySelector('[data-roi-action="pan"]')?.setAttribute('aria-pressed',String(!!d.enabled));}});Shiny.addCustomMessageHandler('fpq-roi-clear',d=>viewers.get(d.id)?.clear());Shiny.addCustomMessageHandler('fpq-roi-reset',d=>viewers.get(d.id)?.fit());

}

init();

})();

