self.onmessage = async () => {
  try {
    const get = async (path) => { const r = await fetch(path); if (!r.ok) throw new Error(`Could not load ${path} (HTTP ${r.status}).`); return r.text(); };
    const [meta, raw] = await Promise.all([get('../meta.tsv'), get('../vectors.tsv')]);
    postMessage({type:'progress', message:'Calculating principal components…'});
    const names = meta.replace(/\r/g, '').split('\n'); if (!names[names.length-1]) names.pop();
    const rows = raw.replace(/\r/g, '').split('\n'); if (!rows[rows.length-1]) rows.pop();
    if (names.length !== rows.length || !rows.length) throw new Error(`Data mismatch: ${names.length} names and ${rows.length} vectors.`);
    const dim = rows[0].split('\t').length, n = rows.length;
    if (dim < 3) throw new Error('Vectors must have at least three dimensions.');
    const data = new Float32Array(n * dim), mean = new Float64Array(dim);
    for (let i=0;i<n;i++) { const parts=rows[i].split('\t'); if(parts.length!==dim) throw new Error(`Vector ${i+1} has an inconsistent dimension.`); for(let j=0;j<dim;j++){ const v=Number(parts[j]); if(parts[j].trim()==='' || !Number.isFinite(v)) throw new Error(`Invalid value in vector ${i+1}.`); data[i*dim+j]=v; mean[j]+=v/n; } }
    const cov=Array.from({length:dim},()=>new Float64Array(dim));
    for(let i=0;i<n;i++) for(let j=0;j<dim;j++){const a=data[i*dim+j]-mean[j]; for(let k=0;k<=j;k++) cov[j][k]+=a*(data[i*dim+k]-mean[k]);}
    for(let j=0;j<dim;j++) for(let k=0;k<j;k++) cov[k][j]=cov[j][k];
    const components=[];
    for(let c=0;c<3;c++) { let v=Float64Array.from({length:dim},(_,j)=>Math.sin((j+1)*(c+1)*1.71)); for(let iter=0;iter<200;iter++){const next=new Float64Array(dim); for(let j=0;j<dim;j++) for(let k=0;k<dim;k++) next[j]+=cov[j][k]*v[k]; for(const prev of components){let dot=0;for(let j=0;j<dim;j++)dot+=next[j]*prev[j];for(let j=0;j<dim;j++)next[j]-=dot*prev[j];} const norm=Math.hypot(...next); if(!norm) throw new Error('Unable to calculate three principal components.'); for(let j=0;j<dim;j++)next[j]/=norm; let diff=0;for(let j=0;j<dim;j++)diff+=(next[j]-v[j])**2;v=next;if(diff<1e-14)break; } components.push(v); }
    const points=new Float32Array(n*3); let max=0;
    for(let i=0;i<n;i++){let len=0;for(let c=0;c<3;c++){let sum=0;for(let j=0;j<dim;j++)sum+=(data[i*dim+j]-mean[j])*components[c][j];points[i*3+c]=sum;len+=sum*sum;}max=Math.max(max,Math.sqrt(len));}
    postMessage({type:'done',names,dim,points,max},[points.buffer]);
  } catch(e) { postMessage({type:'error',message:e.message}); }
};
