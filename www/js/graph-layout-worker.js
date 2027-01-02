// A damped 3D spring layout. Function anchors are inputs and never move.
self.onmessage = ({data}) => {
  const {nodes, edges, scale} = data;
  const count = nodes.length;
  const positions = nodes.map(node => node.position.slice());
  const velocities = nodes.map(() => [0, 0, 0]);
  const unit = Math.max(scale * 0.035, 0.0001);
  const soft = unit * 0.5;
  const frames = 160;
  function step(iteration) {
    const forces = nodes.map(() => [0, 0, 0]);
    // Repulsion keeps nearby synsets apart; softening bounds the force at short distances.
    for (let i=0; i<count; i++) for (let j=i+1; j<count; j++) {
      let dx=positions[i][0]-positions[j][0], dy=positions[i][1]-positions[j][1], dz=positions[i][2]-positions[j][2];
      let distance=Math.hypot(dx,dy,dz);
      if(distance<1e-8){dx=Math.sin(i*17+j*3);dy=Math.cos(i*7+j*13);dz=Math.sin(i*11+j*19);distance=Math.hypot(dx,dy,dz);dx*=soft/distance;dy*=soft/distance;dz*=soft/distance;distance=soft;}
      if(distance>unit*5)continue;
      const strength=0.012*unit*unit*unit/(distance*(distance*distance+soft*soft));
      for(const [k,d] of [[0,dx],[1,dy],[2,dz]]){const f=d*strength;forces[i][k]+=f;forces[j][k]-=f;}
    }
    function spring(i, target, rest, strength, other) {
      const dx=target[0]-positions[i][0],dy=target[1]-positions[i][1],dz=target[2]-positions[i][2],distance=Math.hypot(dx,dy,dz);
      if(distance<1e-10)return;
      const f=strength*(distance-rest)/distance;
      for(const [k,d] of [[0,dx],[1,dy],[2,dz]]){forces[i][k]+=d*f;if(other!==undefined)forces[other][k]-=d*f;}
    }
    for(let i=0;i<count;i++) for(const anchor of nodes[i].anchors) spring(i,anchor,unit,0.055/Math.sqrt(nodes[i].anchors.length));
    for(const [a,b] of edges) if(a!==b) spring(a,positions[b],unit*1.5,0.025,b);
    const cooling=1-0.65*iteration/frames;
    for(let i=0;i<count;i++)for(let k=0;k<3;k++){
      velocities[i][k]=(velocities[i][k]+forces[i][k])*0.78;
      velocities[i][k]=Math.max(-unit*0.35,Math.min(unit*0.35,velocities[i][k]));
      positions[i][k]+=velocities[i][k]*cooling;
    }
  }
  for(let iteration=0;iteration<frames;iteration++){
    step(iteration);
    if(iteration%10===9 || iteration===frames-1)postMessage({positions,done:iteration===frames-1});
  }
};
