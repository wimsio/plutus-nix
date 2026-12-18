// Public data only. No wallet keys, signing, submission or remote service credentials.
export const SDK_VERSION = '0.4.29';
const fail = message => { throw new Error(message); };
const ensure = (ok,message) => { if(!ok) fail(message); };
const own = (o,k) => Object.hasOwn(o,k);
const hex = (s,n) => typeof s==='string' && /^[0-9a-f]*$/i.test(s) && s.length%2===0 && (n===undefined||s.length===n);
const integer = x => { ensure(typeof x==='number' && Number.isSafeInteger(x), 'Unsafe integer in snapshot'); return BigInt(x); };
const unit = s => { ensure(/^[a-f0-9]{56}(?:\.[a-f0-9]{0,64})?$/i.test(s)&&(!s.includes('.')||s.split('.')[1].length%2===0),'Invalid asset unit'); return s.toLowerCase().replace('.',''); };
export function assets(o) {
  const a={lovelace:integer(o.lovelace)};ensure(a.lovelace>0n,'Nonpositive output');
  for(const [k,v] of Object.entries(o.assets||{})){const u=unit(k);ensure(!own(a,u)&&integer(v)>0n,'Invalid asset amount');a[u]=integer(v)}return a;
}
export function encodeData(sdk, d, depth=0) {
  ensure(d && typeof d==='object' && !Array.isArray(d) && depth<32,'Invalid detailed Plutus Data');
  const keys=Object.keys(d).sort().join(',');const next=x=>encodeData(sdk,x,depth+1);
  if(keys==='int')return integer(d.int);
  if(keys==='bytes'){ensure(hex(d.bytes)&&d.bytes.length<=4096,'Invalid bytes');return d.bytes.toLowerCase()}
  if(keys==='constructor,fields'){ensure(Number.isInteger(d.constructor)&&d.constructor>=0&&d.constructor<=0xffffffff&&Array.isArray(d.fields)&&d.fields.length<=128,'Invalid constructor');return new sdk.Constr(d.constructor,d.fields.map(next))}
  if(keys==='list'){ensure(Array.isArray(d.list)&&d.list.length<=128,'Invalid list');return d.list.map(next)}
  if(keys==='map'){ensure(Array.isArray(d.map)&&d.map.length<=128,'Invalid map');const m=new Map(),seen=new Set();for(const x of d.map){ensure(x&&Object.keys(x).sort().join(',')==='k,v','Invalid map entry');const k=next(x.k),id=sdk.Data.to(k);ensure(!seen.has(id),'Duplicate encoded map key');seen.add(id);m.set(k,next(x.v))}return m}
  fail('Unsupported Plutus Data');
}
export const dataCbor=(sdk,d)=>sdk.Data.to(encodeData(sdk,d));
export const SLOT={preprod:{zeroTime:1655769600000,zeroSlot:86400},preview:{zeroTime:1666656000000,zeroSlot:0}};
export function slotTime(network,slot){const cfg=SLOT[network];ensure(cfg&&Number.isSafeInteger(slot)&&slot>=cfg.zeroSlot,'Unsupported Shelley slot');const ms=cfg.zeroTime+(slot-cfg.zeroSlot)*1000;ensure(Number.isSafeInteger(ms),'Slot time exceeds exact range');return ms}
export function deadlineSlot(network,ms,direction){const cfg=SLOT[network];ensure(cfg&&Number.isSafeInteger(ms)&&ms>=cfg.zeroTime,'Deadline must be Shelley-era POSIX milliseconds');ensure(['after','before'].includes(direction),'Unknown boundary');return cfg.zeroSlot+Math[direction==='after'?'ceil':'floor']((ms-cfg.zeroTime)/1000)}
export function protocolParameters(p){
  const n=(k,v,whole=false)=>{ensure(typeof v==='number'&&Number.isFinite(v)&&v>=0&&(!whole||Number.isSafeInteger(v)),`Missing/invalid protocol parameter ${k}`);return v};
  const b=(k,v)=>BigInt(n(k,v,true));const costModels={};
  for(const ver of ['PlutusV1','PlutusV2','PlutusV3']){const model=p.costModels?.[ver];ensure(Array.isArray(model)&&model.length>0&&model.every(Number.isSafeInteger),`Missing ordered cost model ${ver}`);costModels[ver]=model}
  const q={minFeeA:n('txFeePerByte',p.txFeePerByte,true),minFeeB:n('txFeeFixed',p.txFeeFixed,true),maxTxSize:n('maxTxSize',p.maxTxSize,true),maxValSize:n('maxValueSize',p.maxValueSize,true),keyDeposit:b('stakeAddressDeposit',p.stakeAddressDeposit),poolDeposit:b('stakePoolDeposit',p.stakePoolDeposit),drepDeposit:b('dRepDeposit',p.dRepDeposit),govActionDeposit:b('govActionDeposit',p.govActionDeposit),priceMem:n('priceMemory',p.executionUnitPrices?.priceMemory),priceStep:n('priceSteps',p.executionUnitPrices?.priceSteps),maxTxExMem:b('memory',p.maxTxExecutionUnits?.memory),maxTxExSteps:b('steps',p.maxTxExecutionUnits?.steps),coinsPerUtxoByte:b('utxoCostPerByte',p.utxoCostPerByte),collateralPercentage:n('collateralPercentage',p.collateralPercentage,true),maxCollateralInputs:n('maxCollateralInputs',p.maxCollateralInputs,true),minFeeRefScriptCostPerByte:n('minFeeRefScriptCostPerByte',p.minFeeRefScriptCostPerByte),costModels};
  ensure(q.maxTxSize>0&&q.maxValSize>0&&q.coinsPerUtxoByte>0n&&q.maxCollateralInputs>0&&q.maxTxExMem>0n&&q.maxTxExSteps>0n,'Invalid zero protocol limits');return q;
}
export function toUtxo(sdk,o){
  ensure(o&&typeof o.ref==='string'&&/^[a-f0-9]{64}#\d{1,5}$/.test(o.ref),'Invalid reviewed output ref');
  const [txHash,ix]=o.ref.split('#');const u={txHash,outputIndex:Number(ix),address:o.address,assets:assets(o)};
  ensure(!o.hasReferenceScript,'Reference-script inputs not yet supported');ensure(!o.unrecognizedDatumMetadata,'Unknown node datum metadata; use CLI fallback');
  if(o.datum!==undefined){
    const cbor=dataCbor(sdk,o.datum);
    ensure(typeof sdk.datumToHash==='function','SDK missing datum hash support');
    ensure(hex(o.datumHash,64),'Node must supply inline datum hash; cannot safely reconstruct unknown bytes');
    // Cardano CLI may provide original CBOR. Check both original bytes and decoded data.
    const raw=o.datumCbor||cbor;ensure(hex(raw)&&sdk.datumToHash(raw)===o.datumHash,'Inline datum hash mismatch; use CLI fallback');
    ensure(sdk.Data.to(sdk.Data.from(raw))===sdk.Data.to(sdk.Data.from(cbor)),'Inline datum differs from detailed JSON');u.datum=raw;
  }else ensure(!o.datumHash,'Hash-only datum unsupported; use CLI fallback');
  return u;
}
export function reviewedProvider(sdk,snapshot){
  const ps=protocolParameters(snapshot.protocol);const rows=Object.values(snapshot.utxos).map(o=>toUtxo(sdk,o));
  const ref=u=>u.txHash+'#'+u.outputIndex,byRef=new Map(rows.map(u=>[ref(u),u]));ensure(byRef.size===rows.length,'Duplicate reviewed UTxO');
  const byAddr=a=>{ensure(typeof a==='string','Credential-wide queries unavailable in local snapshot');return rows.filter(u=>u.address===a)};
  return {byRef,provider:{
    getProtocolParameters:async()=>ps,getUtxos:async a=>byAddr(a),getUtxosWithUnit:async(a,u)=>byAddr(a).filter(x=>own(x.assets,u)),
    getUtxosByOutRef:async refs=>refs.map(ref).map(r=>byRef.get(r)).filter(Boolean),
    getUtxoByUnit:async()=>fail('Global NFT index unavailable; choose explicit reviewed UTxO'),
    getDatum:async h=>{const u=rows.find(x=>x.datum&&sdk.datumToHash(x.datum)===h);ensure(u,'Datum not in reviewed snapshot');return u.datum},
    getDelegation:async()=>fail('Stake delegation unavailable in this runtime'),
    evaluateTx:async()=>fail('Remote evaluator disabled: use Lucid local UPLC evaluation'),
    submitTx:async()=>fail('Submission disabled in unsigned runtime'),awaitTx:async()=>fail('Use Studio node confirmation after external submission')
  }};
}
export async function buildUnsigned(sdk,snapshot){
  const {request:r,network,script}=snapshot;ensure(['preprod','preview'].includes(network)&&['lock','spend','mint'].includes(r.kind),'Native adapter supports lock/spend/mint testnet only');
  ensure(['PlutusV1','PlutusV2','PlutusV3'].includes(script.type)&&hex(script.script)&&hex(script.hash,56),'Unsupported script artifact');
  const validator={type:script.type,script:script.script};ensure(sdk.validatorToScriptHash(validator)===script.hash,'SDK script hash differs from exported artifact; use CLI fallback');
  const {provider,byRef}=reviewedProvider(sdk,snapshot);const get=ref=>{const u=byRef.get(ref);ensure(u,'Missing reviewed UTxO '+ref);return u};
  const funding=r.inputs.map(get);ensure(funding.length&&funding.every(u=>u.address===r.change&&!u.datum),'Funding must be reviewed key inputs without datum');
  const col=r.collateral?get(r.collateral):null;ensure(r.kind==='lock'||(col&&col.address===r.change&&Object.keys(col.assets).length===1&&!col.datum),'Separate reviewed pure-ADA collateral required');
  const lucid=await sdk.Lucid(provider,network==='preprod'?'Preprod':'Preview');lucid.selectWallet.fromAddress(r.change,[...funding,...(col?[col]:[])]);
  let tx=lucid.newTx();
  // Lock: automatic selection from reviewed funding candidates. Spend/mint: reserve the chosen collateral by explicitly collecting reviewed funding candidates.
  if(col)tx=tx.collectFrom(funding);
  if(r.kind==='lock'){const address=sdk.validatorToAddress(network==='preprod'?'Preprod':'Preview',validator);ensure(address===snapshot.scriptAddress,'SDK script address differs from reviewed address');tx=tx.pay.ToContract(address,{kind:'inline',value:dataCbor(sdk,r.datum)},assets(r))}
  if(r.kind==='spend'){const input=get(r.scriptInput);ensure(input.address===snapshot.scriptAddress&&input.datum,'Wrong spending input');tx=tx.collectFrom([input],dataCbor(sdk,r.redeemer)).attach.SpendingValidator(validator)}
  if(r.kind==='mint'){const mint={};for(const [name,v] of Object.entries(r.mint)){ensure(hex(name)&&name.length<=64&&integer(v)!==0n,'Invalid mint quantity');mint[script.hash+name.toLowerCase()]=integer(v)}tx=tx.mintAssets(mint,dataCbor(sdk,r.redeemer)).attach.MintingPolicy(validator)}
  for(const o of r.outputs||[]){tx=o.datum===undefined?tx.pay.ToAddress(o.address,assets(o)):tx.pay.ToAddressWithData(o.address,{kind:'inline',value:dataCbor(sdk,o.datum)},assets(o))}
  for(const h of r.signers)tx=tx.addSignerKey(h);
  for(const [key,fn] of [['validFrom','validFrom'],['validUntil','validTo']])if(r[key]!==undefined){const t=slotTime(network,r[key]);ensure(lucid.unixTimeToSlot(t)===r[key],'SDK slot configuration differs');tx=tx[fn](t)}
  const completed=await tx.complete({coinSelection:true,localUPLCEval:true,changeAddress:r.change});
  const cbor=completed.toCBOR(),txid=completed.toHash();ensure(hex(cbor)&&cbor.length>0&&hex(txid,64),'SDK returned invalid transaction');
  return {engine:'lucid-evolution',sdkVersion:SDK_VERSION,network,kind:r.kind,cbor,txid};
}
