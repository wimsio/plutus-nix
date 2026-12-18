'use strict';
window.CoxyAPI = (() => {
  let session = null;
  async function get(path) { const r=await fetch(path,{cache:'no-store'}); const d=await r.json(); if(!r.ok) throw Error(d.error||'Request failed'); return d; }
  async function ready() { if (!session) session=await get('/api/session'); return session; }
  async function post(path,data) { const s=await ready(); const r=await fetch(path,{method:'POST',headers:{'Content-Type':'application/json','X-Studio-Token':s.token},body:JSON.stringify(data)}); const d=await r.json(); if(!r.ok) throw Error(d.error||'Request failed'); return d; }
  async function wait(id,onLog,onState) { let offset=0; for(;;){ const x=await get('/api/job?id='+encodeURIComponent(id)+'&offset='+offset); offset=x.offset; if(x.text&&onLog) onLog(x.text); if(onState) onState(x.job); if(x.job.status!=='running'){ if(x.more) continue; return x.job; } await new Promise(r=>setTimeout(r,650)); } }
  function downloadJSON(name,obj){ const u=URL.createObjectURL(new Blob([JSON.stringify(obj,null,2)],{type:'application/json'})); const a=document.createElement('a'); a.href=u;a.download=name;a.click();setTimeout(()=>URL.revokeObjectURL(u),1000); }
  return {get,post,ready,wait,downloadJSON};
})();
