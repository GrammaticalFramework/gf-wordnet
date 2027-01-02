const canvas=document.querySelector('#plot'), ctx=canvas.getContext('2d'), area=document.querySelector('#canvas-area');
const loading=document.querySelector('#loading'), node_tooltip=document.querySelector('#node-tooltip');
const graphDepth=document.querySelector('#graph-depth');
let graphNodes=[], graphEdges=[], graphMembers=new Set(), nameIndex=new Map(), graphRequest=0, graphScreen=new Map(), hoveredSynset=null, layoutWorker=null, selected=new Set(), graphCache=new Map();
let names=[],points=null,max=1,angleX=-0.25,angleY=0.45,zoom=1,hovered=-1,screenX,screenY,screenR,drag=null,dirty=true;
function resize(){const dpr=window.devicePixelRatio||1;canvas.width=Math.round(area.clientWidth*dpr);canvas.height=Math.round(area.clientHeight*dpr);ctx.setTransform(dpr,0,0,dpr,0,0);dirty=true;}
window.addEventListener('resize',resize);resize();
function draw(){requestAnimationFrame(draw);if(!dirty||!points)return;dirty=false;const w=area.clientWidth,h=area.clientHeight;ctx.clearRect(0,0,w,h);const cx=w/2,cy=h*.54,scale=Math.min(w,h)*.42*zoom/max,sy=Math.sin(angleY),cyy=Math.cos(angleY),sx=Math.sin(angleX),cxx=Math.cos(angleX);screenX=new Float32Array(names.length);screenY=new Float32Array(names.length);screenR=new Float32Array(names.length);
  const transformed=[];for(let i=0;i<names.length;i++){const x=points[i*3],y=points[i*3+1],z=points[i*3+2],xx=x*cyy+z*sy,zz=-x*sy+z*cyy,yy=y*cxx-zz*sx,depth=y*sx+zz*cxx;const perspective=3/(3-depth/max*.6);screenX[i]=cx+xx*scale*perspective;screenY[i]=cy-yy*scale*perspective;screenR[i]=Math.max(1,1.35*perspective);transformed.push([i,depth]);}
  transformed.sort((a,b)=>a[1]-b[1]);for(const [i,depth] of transformed){const x=screenX[i],y=screenY[i];if(x<0||x>w||y<0||y>h)continue;const alpha=Math.max(.24,Math.min(.85,.48+depth/max*.35));const member=selected.size>0 && graphMembers.has(i);ctx.fillStyle=selected.has(i) ? "rgba(190, 35, 40, 1)" : member ? "rgba(0, 62, 155, 0.95)" : `rgba(50, 86, 155, ${selected.size>0 ? alpha*.08 : alpha})`;ctx.beginPath();ctx.arc(x,y,member ? Math.max(3,screenR[i]*2) : screenR[i],0,Math.PI*2);ctx.fill();}
  // Synset positions are updated by the force layout worker.
  graphScreen=new Map();
  for(const node of graphNodes){const [x,y,z]=node.position,xx=x*cyy+z*sy,zz=-x*sy+z*cyy,yy=y*cxx-zz*sx,depth=y*sx+zz*cxx,perspective=3/(3-depth/max*.6);graphScreen.set(node.id,[cx+xx*scale*perspective,cy-yy*scale*perspective]);}
  ctx.lineWidth=1;
  for(const node of graphNodes){const a=graphScreen.get(node.id);for(const member of node.members){ctx.strokeStyle='rgba(42, 75, 141, .25)';ctx.beginPath();ctx.moveTo(a[0],a[1]);ctx.lineTo(screenX[member],screenY[member]);ctx.stroke();}}
  for(const edge of graphEdges){const a=graphScreen.get(edge.from),b=graphScreen.get(edge.to);if(!a||!b)continue;const dx=b[0]-a[0],dy=b[1]-a[1],length=Math.hypot(dx,dy);ctx.strokeStyle='rgba(99, 76, 158, .3)';ctx.fillStyle='rgba(99, 76, 158, .45)';ctx.beginPath();ctx.moveTo(a[0],a[1]);ctx.lineTo(b[0],b[1]);ctx.stroke();if(length>10){const x=b[0]-dx/length*7,y=b[1]-dy/length*7;ctx.beginPath();ctx.moveTo(x,y);ctx.lineTo(x-dx/length*6-dy/length*3,y-dy/length*6+dx/length*3);ctx.lineTo(x-dx/length*6+dy/length*3,y-dy/length*6-dx/length*3);ctx.closePath();ctx.fill();}if(zoom>=8 && length>0){const x=(a[0]+b[0])/2,y=(a[1]+b[1])/2;let angle=Math.atan2(dy,dx);if(angle>Math.PI/2 || angle< -Math.PI/2)angle+=Math.PI;ctx.save();ctx.translate(x,y);ctx.rotate(angle);ctx.font='8px sans-serif';ctx.textAlign='center';ctx.lineWidth=3;ctx.strokeStyle='rgba(238, 238, 238, .95)';ctx.strokeText(edge.type,0,-3);ctx.fillStyle='#59467f';ctx.fillText(edge.type,0,-3);ctx.restore();}}
  for(const node of graphNodes){const [x,y]=graphScreen.get(node.id);ctx.fillStyle='rgba(102, 79, 166, .55)';ctx.beginPath();ctx.moveTo(x,y-5);ctx.lineTo(x+5,y);ctx.lineTo(x,y+5);ctx.lineTo(x-5,y);ctx.closePath();ctx.fill();}
  if(hoveredSynset!==null && graphScreen.has(hoveredSynset)){const [x,y]=graphScreen.get(hoveredSynset);ctx.strokeStyle='#172e64';ctx.lineWidth=1;ctx.beginPath();ctx.arc(x,y,8,0,Math.PI*2);ctx.stroke();}
  for(const [index,color] of [[hovered,'#172e64'],...Array.from(selected,index=>[index,'#be2328'])])if(index>=0){const x=screenX[index],y=screenY[index];ctx.strokeStyle=color;ctx.lineWidth=1;ctx.beginPath();ctx.arc(x,y,8,0,Math.PI*2);ctx.stroke();ctx.fillStyle=color;ctx.beginPath();ctx.arc(x,y,3,0,Math.PI*2);ctx.fill();}
  // At maximum zoom, label the functions belonging to the selected graph.
  if(zoom>=8 && selected.size){ctx.font='12px "DM Sans", sans-serif';ctx.textBaseline='middle';for(const index of graphMembers){const x=screenX[index],y=screenY[index];if(x<0||x>w||y<0||y>h)continue;const label=names[index];ctx.lineWidth=3;ctx.strokeStyle='rgba(238, 238, 238, .95)';ctx.strokeText(label,x+7,y);ctx.fillStyle='#102858';ctx.fillText(label,x+7,y);}ctx.textBaseline='alphabetic';}
  // Principal component axes rotate with the same view as the points.
  const originX=w-70,originY=h-95,axisSize=35;[[1,0,0,'#3155a3','1'],[0,1,0,'#5585b7','2'],[0,0,1,'#7958a5','3']].forEach(([x,y,z,color,label])=>{let xx=x*cyy+z*sy,zz=-x*sy+z*cyy,yy=y*cxx-zz*sx;ctx.strokeStyle=color;ctx.fillStyle=color;ctx.lineWidth=1.5;ctx.beginPath();ctx.moveTo(originX,originY);ctx.lineTo(originX+xx*axisSize,originY-yy*axisSize);ctx.stroke();ctx.font='10px sans-serif';ctx.fillText(label,originX+xx*axisSize+3,originY-yy*axisSize-3);});
}requestAnimationFrame(draw);
function nearest(e,graphOnly=false){if(!screenX)return -1;const rect=canvas.getBoundingClientRect(),x=e.clientX-rect.left,y=e.clientY-rect.top;let best=-1,dist=100;for(let i=0;i<names.length;i++){if(graphOnly && selected.size && !graphMembers.has(i))continue;const dx=screenX[i]-x,dy=screenY[i]-y,d=dx*dx+dy*dy;if(d<dist){dist=d;best=i;}}return best;}
function toggleSelection(i){
  if(i<0)return;
  if(selected.has(i))selected.delete(i);else {selected.add(i);search.value='';results.replaceChildren();}
  updateSelection();
}
function clearSelection(){selected.clear();updateSelection();}
async function loadGraph(index){
  if(!graphCache.has(index)){
    const pending=fetch('SenseService.fcgi?context_id='+encodeURIComponent(names[index])).then(response=>{
      if(!response.ok)throw new Error('HTTP '+response.status);
      return response.json();
    }).then(data=>{if(!data.graph || typeof data.graph!=='object')throw new Error('Invalid graph response');return data;});
    graphCache.set(index,pending);
    pending.catch(()=>{if(graphCache.get(index)===pending)graphCache.delete(index);});
  }
  return graphCache.get(index);
}
async function updateSelection(){
  if(layoutWorker){layoutWorker.terminate();layoutWorker=null;}
  const previousPositions=new Map(graphNodes.map(node=>[node.id,node.position]));
  hoveredSynset=null;graphNodes=[];graphEdges=[];graphMembers=new Set(selected);const request=++graphRequest;
  const header=document.querySelector('.selection-header'),list=document.querySelector('#selected-name');
  header.hidden=selected.size===0;list.replaceChildren();if(!selected.size)document.querySelector('#graph-status').textContent='';dirty=true;
  for(const index of selected){const row=document.createElement('tr'),td=document.createElement('td'),remove=document.createElement('input'),label=document.createTextNode(names[index]);remove.type='checkbox';remove.checked=true;remove.onclick=()=>toggleSelection(index);td.append(remove,label);row.append(td);list.append(row);}
  if(!selected.size)return;
  const graphStatus=document.querySelector('#graph-status');graphStatus.textContent='Loading semantic graphs…';
  const selection=Array.from(selected);
  try {
    const responses=await Promise.allSettled(selection.map(loadGraph));if(request!==graphRequest)return;
    const failures=responses.filter(response=>response.status==='rejected').length;
    const merged=new Map(),edgeKeys=new Set();
    for(const response of responses){if(response.status!=='fulfilled')continue;
      for(const [id,node] of Object.entries(response.value.graph)){
        if(!(node.dist<=Number(graphDepth.value)/50))continue;
        let entry=merged.get(id);if(!entry){entry={funs:new Set(),ptrs:[],gloss:node.gloss};merged.set(id,entry);}
        for(const name of (node.funs||[]))entry.funs.add(name);
        if(!entry.gloss && node.gloss)entry.gloss=node.gloss;
        for(const pointer of (node.ptrs||[])){const key=JSON.stringify([id,String(pointer[1]),pointer[0]]);if(!edgeKeys.has(key)){edgeKeys.add(key);entry.ptrs.push(pointer);}}
      }
    }
    const nodes=[],edges=[],byId=new Map();
    for(const [id,node] of merged){
      const members=Array.from(node.funs,name=>nameIndex.get(name)).filter(index=>index!==undefined);
      const anchors=members.map(index=>[points[index*3],points[index*3+1],points[index*3+2]]);
      const position=previousPositions.get(id)?.slice() || (anchors.length ? [0,1,2].map(c=>anchors.reduce((sum,p)=>sum+p[c],0)/anchors.length) : null);
      const item={id,position,members,anchors,gloss:node.gloss,neighbors:[]};nodes.push(item);byId.set(id,item);
      for(const pointer of node.ptrs)edges.push({from:id,to:String(pointer[1]),type:String(pointer[0])});
    }
    for(const edge of edges){const a=byId.get(edge.from),b=byId.get(edge.to);if(a&&b){a.neighbors.push(b);b.neighbors.push(a);}}
    // Seed unanchored synsets from an adjacent placed node. Only components with
    // no path to a fixed function lack a meaningful position in the embedding.
    const queue=nodes.filter(node=>node.anchors.length),reachable=new Set(queue);let next=0;
    while(next<queue.length){const node=queue[next++];for(const neighbor of node.neighbors)if(!reachable.has(neighbor)){reachable.add(neighbor);if(!neighbor.position){const seed=queue.length+1,offset=max*.025;neighbor.position=node.position.map((value,c)=>value+offset*Math.sin(seed*(c+1)*1.71));}queue.push(neighbor);}}
    const placed=nodes.filter(node=>reachable.has(node)),indices=new Map(placed.map((node,index)=>[node.id,index]));
    graphNodes=placed;graphEdges=edges.filter(edge=>indices.has(edge.from)&&indices.has(edge.to));graphMembers=new Set([...selection,...nodes.flatMap(node=>node.members)]);
    const omitted=nodes.length-placed.length;
    const description=placed.length+' synsets · '+graphEdges.length+' pointers'+(omitted?' · '+omitted+' disconnected':'')+(failures?' · '+failures+' graph'+(failures===1?'':'s')+' failed to load':'');
    graphStatus.textContent=description+(placed.length?' · arranging…':'');dirty=true;
    if(placed.length){
      layoutWorker=new Worker('js/graph-layout-worker.js');
      layoutWorker.onmessage=({data:layout})=>{if(request!==graphRequest)return;for(let n=0;n<placed.length;n++)placed[n].position=layout.positions[n];dirty=true;if(layout.done){graphStatus.textContent=description;layoutWorker.terminate();layoutWorker=null;}};
      layoutWorker.onerror=()=>{if(request===graphRequest){graphStatus.textContent=description+' · layout failed';layoutWorker.terminate();layoutWorker=null;}};
      layoutWorker.postMessage({nodes:placed.map(node=>({position:node.position,anchors:node.anchors})),edges:graphEdges.map(edge=>[indices.get(edge.from),indices.get(edge.to)]),scale:max});
    }
  } catch(error){if(request===graphRequest)graphStatus.textContent='Semantic graph unavailable: '+error.message;}
}
canvas.addEventListener('pointerdown',e=>{drag={x:e.clientX,y:e.clientY,moved:false};canvas.setPointerCapture(e.pointerId)});
canvas.addEventListener('pointermove',e=>{if(drag){const dx=e.clientX-drag.x,dy=e.clientY-drag.y;if(Math.abs(dx)+Math.abs(dy)>0)drag.moved=true;angleY+=dx*.007;angleX+=dy*.007;drag.x=e.clientX;drag.y=e.clientY;dirty=true;node_tooltip.hidden=true;}else{const rect=area.getBoundingClientRect(),x=e.clientX-rect.left,y=e.clientY-rect.top;let synset=null,best=100;for(const node of graphNodes){const position=graphScreen.get(node.id);if(!position)continue;const distance=(position[0]-x)**2+(position[1]-y)**2;if(distance<best){best=distance;synset=node;}}const synsetId=synset?synset.id:null;if(synsetId!==hoveredSynset){hoveredSynset=synsetId;dirty=true;}const i=synset?-1:nearest(e,true);if(i!==hovered){hovered=i;dirty=true;}node_tooltip.hidden=!synset&&i<0;if(synset||i>=0){node_tooltip.textContent=synset?(synset.gloss||'Synset '+synset.id):names[i];node_tooltip.style.left=Math.max(0,Math.min(x+14,rect.width-280))+'px';node_tooltip.style.top=Math.max(0,y-32)+'px';}}});
canvas.addEventListener('pointerup',e=>{if(drag&&!drag.moved)toggleSelection(nearest(e));drag=null});canvas.addEventListener('pointercancel',()=>drag=null);canvas.addEventListener('pointerleave',()=>{hovered=-1;hoveredSynset=null;node_tooltip.hidden=true;dirty=true});canvas.addEventListener('wheel',e=>{e.preventDefault();zoom=Math.max(.25,Math.min(8,zoom*Math.exp(-e.deltaY*.001)));dirty=true},{passive:false});
document.querySelector('#reset').onclick=()=>{angleX=-.25;angleY=.45;zoom=1;dirty=true};document.querySelector('#clear-selection').onclick=clearSelection;
graphDepth.addEventListener('input',updateSelection);
const search=document.querySelector('#search'),results=document.querySelector('#results');search.addEventListener('input',()=>{
  results.replaceChildren();const q=search.value.trim().toLowerCase();if(!q||!points)return;
  const matches=[];for(let i=0;i<names.length&&matches.length<12;i++)if(names[i].toLowerCase().startsWith(q)){
    const button=document.createElement('button'),name=document.createElement('strong');name.textContent=names[i];button.append(name);
    button.onclick=()=>{toggleSelection(i);results.replaceChildren();};results.append(button);matches.push({name:names[i],button});
  }
  if(!matches.length){const p=document.createElement('p');p.textContent='No matching functions';results.append(p);return;}
  fetch('SenseService.fcgi?lexical_ids='+encodeURIComponent(matches.map(match=>match.name).join(' ')))
    .then(response=>{if(!response.ok)throw new Error('HTTP '+response.status);return response.json();})
    .then(data=>{const glosses=new Map();for(const sense of data.result||[])for(const name of Object.keys(sense.lex_ids||{})){
      if(sense.gloss){if(!glosses.has(name))glosses.set(name,new Set());glosses.get(name).add(sense.gloss);}
    }for(const match of matches){const gloss=glosses.get(match.name);if(match.button.isConnected&&gloss)match.button.append(document.createTextNode(' — '+Array.from(gloss).join('; ')));}})
    .catch(()=>{});
});
const worker=new Worker('js/embedding-worker.js');worker.onmessage=({data})=>{if(data.type==='progress'){document.querySelector('#loading-detail').textContent=data.message;}else if(data.type==='error'){document.querySelector('.spinner').style.display='none';document.querySelector('#loading-title').textContent='Could not load the data';document.querySelector('#loading-detail').textContent=data.message+' Run the viewer with python3 server.py and check your connection.';}else{names=data.names;nameIndex=new Map(names.map((name,index)=>[name,index]));points=data.points;max=data.max||1;loading.hidden=true;dirty=true}};worker.onerror=()=>{document.querySelector('#loading-title').textContent='Could not process the data';document.querySelector('#loading-detail').textContent='Please reload the page and try again.';};worker.postMessage({});
