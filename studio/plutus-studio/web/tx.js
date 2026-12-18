'use strict';
window.CoxyTx = (()=>{
 const $=(r,n)=>r.querySelector('[data-field="'+n+'"]');
 const unit={constructor:0,fields:[]};
 function mount(root,kind='lock'){
  root.innerHTML=`<div class="form-grid"><label>Action<select data-field="kind"><option value="publish">Publish reference script</option><option value="lock">Lock / initialize state</option><option value="spend">Spend / update state</option><option value="mint">Mint / burn assets</option></select></label><label>Fee payer / change address<input data-field="change" placeholder="addr_test1…" autocomplete="off" spellcheck="false"></label></div>
  <label>Funding UTxOs <small>One txid#index per line; select from public wallet UTxOs.</small><textarea data-field="inputs" rows="2" placeholder="64-hex-txid#0" spellcheck="false"></textarea></label>
  <div data-show="publish lock"><div class="form-grid"><label>Output lovelace<input data-field="lovelace" type="number" min="1" step="1" value="3000000"></label><label data-show="lock">Native assets (JSON map)<textarea data-field="assets" rows="2">{}</textarea></label></div></div>
  <label data-show="lock">Inline datum · detailed schema JSON<textarea data-field="datum" rows="4" spellcheck="false">{"constructor":0,"fields":[]}</textarea></label>
  <label data-show="spend">Script UTxO (must have inline datum)<input data-field="scriptInput" placeholder="64-hex-txid#0" spellcheck="false"></label>
  <label data-show="spend mint">ADA-only collateral UTxO<input data-field="collateral" placeholder="Different from all regular inputs" spellcheck="false"></label>
  <label data-show="spend mint">Redeemer · detailed schema JSON<textarea data-field="redeemer" rows="4" spellcheck="false">{"constructor":0,"fields":[]}</textarea></label>
  <label data-show="mint">Mint / burn · hex token name to signed quantity<textarea data-field="mint" rows="3">{}</textarea></label>
  <label data-show="spend mint">Explicit outputs · JSON array <small>Each object: address, lovelace, optional assets map and datum. Add continuing state and payout outputs as required by the validator.</small><textarea data-field="outputs" rows="5" placeholder='[{"address":"addr_test1…","lovelace":2000000}]' spellcheck="false">[]</textarea></label>
  <label>Required public payment key hashes <small>One 56-hex hash per line. Required signers must also sign externally.</small><textarea data-field="signers" rows="2" spellcheck="false"></textarea></label>
  <div class="form-grid"><label>Valid from slot (optional)<input data-field="validFrom" type="number" min="0"></label><label>Valid until slot (optional)<input data-field="validUntil" type="number" min="0"></label></div>
  <label>Type TESTNET after reviewing parameters, outputs, fees and script constraints<input data-field="review" autocomplete="off" placeholder="TESTNET"></label>`;
  $(root,'kind').value=kind; $(root,'kind').addEventListener('change',()=>visibility(root)); visibility(root);
 }
 function visibility(root){let k=$(root,'kind').value;root.querySelectorAll('[data-show]').forEach(x=>x.hidden=!x.dataset.show.split(' ').includes(k));}
 function read(root,artifact){
  let v=n=>$(root,n).value.trim(), lines=n=>v(n).split(/\s+/).filter(Boolean), j=n=>{try{return JSON.parse(v(n),(_k,x)=>{if(typeof x==='number'&&!Number.isSafeInteger(x))throw Error('Unsafe integer');return x})}catch{throw Error('Invalid JSON in '+n)}}, num=n=>{const x=Number(v(n));if(!v(n)||!Number.isSafeInteger(x))throw Error('Invalid safe integer in '+n);return x};
  const kind=v('kind'), d={op:'tx',kind,artifact,change:v('change'),inputs:lines('inputs'),signers:lines('signers'),review:v('review')};
  for(const n of ['validFrom','validUntil']) if(v(n))d[n]=num(n);
  if(['publish','lock'].includes(kind))d.lovelace=num('lovelace');
  if(kind==='lock'){d.datum=j('datum');d.assets=j('assets')}
  if(['spend','mint'].includes(kind)){d.collateral=v('collateral');d.redeemer=j('redeemer');d.outputs=j('outputs')}
  if(kind==='spend')d.scriptInput=v('scriptInput'); if(kind==='mint')d.mint=j('mint');return d;
 }
 function setData(root,datum,redeemer){$(root,'datum').value=JSON.stringify(datum,null,2);$(root,'redeemer').value=JSON.stringify(redeemer,null,2)}
 function setField(root,n,v){$(root,n).value=v;if(n==='kind')visibility(root)}
 function useTestWallet(root,w,u){
  const own=Object.entries(u).filter(([_,o])=>o.address===w.address&&Number.isSafeInteger(o.value?.lovelace)&&o.value.lovelace>0);
  const pure=own.filter(([_,o])=>Object.keys(o.value).length===1).sort((a,b)=>a[1].value.lovelace-b[1].value.lovelace);
  const col=pure.find(([_,o])=>o.value.lovelace>=5000000);const funding=pure.filter(([ref])=>ref!==col?.[0]).sort((a,b)=>b[1].value.lovelace-a[1].value.lovelace).slice(0,20);
  setField(root,'change',w.address);setField(root,'signers',w.paymentKeyHash);setField(root,'collateral',col?.[0]||'');setField(root,'inputs',funding.map(([ref])=>ref).join('\n'));
  if(!funding.length||!col)throw Error('Need separate funding and pure-ADA collateral UTxOs. Fund from faucet or prepare collateral. Review selections manually.');
 }
 function copyResult(root,j){root.replaceChildren();const p=document.createElement('p');p.textContent=j.status==='pass'?(j.result?.message||'Operation completed'):j.message||j.status;root.append(p);if(j.result?.txid){const code=document.createElement('pre');code.textContent=j.result.txid+'\n'+(j.result.view||'');root.append(code);if(j.op==='tx'){const a=document.createElement('a');a.href='/api/download?kind=body&id='+j.id;a.textContent='Download unsigned transaction body';a.className='button primary';root.append(a);if(j.network==='preprod'&&j.result.changeAddress){const hint=document.createElement('p');hint.textContent='For the dedicated test wallet, review and sign in your project terminal:';const cmd=document.createElement('pre');cmd.textContent='./plutus-studio/preprod.sh sign '+j.id;root.append(hint,cmd)}}}else if(j.result){const pre=document.createElement('pre');pre.textContent=JSON.stringify(j.result,null,2);root.append(pre)}}
 return {mount,read,setData,setField,copyResult,useTestWallet,unit};
})();
