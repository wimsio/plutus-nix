// Genuine Helios off-chain SDK. Only reviewed public data crosses this boundary.
import * as L from '@helios-lang/ledger';
import * as U from '@helios-lang/uplc';
import {makeTxBuilder} from '@helios-lang/tx-utils';
export const SDK_VERSION='0.6.42';
export const hex=x=>Buffer.from(x).toString('hex');
const need=(x,m)=>{if(!x)throw Error(m)};
const isHex=(x,n)=>typeof x==='string'&&/^(?:[0-9a-f]{2})*$/i.test(x)&&(n===undefined||x.length===n);
const int=x=>{need(Number.isSafeInteger(x),'Unsafe integer');return BigInt(x)};
export function encodeData(d,depth=0){
  need(d&&typeof d==='object'&&!Array.isArray(d)&&depth<32,'Invalid detailed Plutus Data');
  const k=Object.keys(d).sort().join(','),next=x=>encodeData(x,depth+1);
  const list=x=>{need(Array.isArray(x)&&x.length<=128,'Invalid data list');return x};
  if(k==='int')return U.makeIntData(int(d.int));
  if(k==='bytes'){need(isHex(d.bytes)&&d.bytes.length<=4096,'Invalid bytes');return U.makeByteArrayData(d.bytes)}
  if(k==='constructor,fields'){need(Number.isSafeInteger(d.constructor)&&d.constructor>=0&&d.constructor<=0xffffffff,'Invalid constructor');return U.makeConstrData(d.constructor,list(d.fields).map(next))}
  if(k==='list')return U.makeListData(list(d.list).map(next));
  if(k==='map'){const seen=new Set();return U.makeMapData(list(d.map).map(x=>{need(x&&Object.keys(x).sort().join(',')==='k,v','Invalid map entry');const key=next(x.k),id=hex(key.toCbor());need(!seen.has(id),'Duplicate encoded map key');seen.add(id);return [key,next(x.v)]}))}
  throw Error('Unsupported data shape');
}
export const dataCbor=d=>hex(encodeData(d).toCbor());
function value(o){
  need(int(o.lovelace)>0n,'Nonpositive value');
  const grouped=new Map();
  for(const [key,qty] of Object.entries(o.assets||{})){
    const [policy,name='',...rest]=key.split('.');need(!rest.length&&isHex(policy,56)&&isHex(name)&&name.length<=64&&int(qty)>0n,'Invalid asset');
    if(!grouped.has(policy))grouped.set(policy,[]);grouped.get(policy).push([name,int(qty)]);
  }
  return L.makeValue(int(o.lovelace),L.makeAssets([...grouped]));
}
export function networkParams(p,network,tip){
  const starts={preprod:[1655769600000,86400],preview:[1666656000000,0]},start=starts[network];need(start,'Testnet only');
  const n=(v,name,integer=false)=>{need(typeof v==='number'&&Number.isFinite(v)&&v>=0&&(!integer||Number.isSafeInteger(v)),'Invalid protocol parameter '+name);return v};
  const costs=v=>{const x=p.costModels?.[v];need(Array.isArray(x)&&x.length&&x.every(Number.isSafeInteger),'Missing ordered '+v+' cost model');return x};
  const slot=n(tip.slot,'tip.slot',true);need(slot>=start[1],'Unsupported tip slot');
  return {collateralPercentage:n(p.collateralPercentage,'collateral',true),costModelParamsV1:costs('PlutusV1'),costModelParamsV2:costs('PlutusV2'),costModelParamsV3:costs('PlutusV3'),exCpuFeePerUnit:n(p.executionUnitPrices?.priceSteps,'steps'),exMemFeePerUnit:n(p.executionUnitPrices?.priceMemory,'memory'),maxCollateralInputs:n(p.maxCollateralInputs,'maxCollateralInputs',true),maxTxExCpu:n(p.maxTxExecutionUnits?.steps,'max steps',true),maxTxExMem:n(p.maxTxExecutionUnits?.memory,'max memory',true),maxTxSize:n(p.maxTxSize,'size',true),refScriptsFeePerByte:n(p.minFeeRefScriptCostPerByte,'reference fee'),refTipSlot:slot,refTipTime:start[0]+(slot-start[1])*1000,secondsPerSlot:1,stakeAddrDeposit:n(p.stakeAddressDeposit,'stake deposit',true),txFeeFixed:n(p.txFeeFixed,'fixed fee',true),txFeePerByte:n(p.txFeePerByte,'fee per byte',true),utxoDepositPerByte:n(p.utxoCostPerByte,'utxo deposit',true)};
}
function utxo(o){
  need(o&&/^[a-f0-9]{64}#\d{1,5}$/.test(o.ref),'Invalid reviewed reference');
  need(!o.hasReferenceScript&&!o.unrecognizedDatumMetadata,'Unsupported input metadata; use CLI');
  let datum;
  if(o.datum!==undefined){
    const expected=encodeData(o.datum),raw=o.datumCbor||hex(expected.toCbor());
    need(isHex(raw)&&isHex(o.datumHash,64),'Missing inline datum identity');
    const actual=U.decodeUplcData(raw);need(hex(actual.toCbor())===hex(expected.toCbor()),'Inline datum content mismatch');
    datum=L.makeInlineTxOutputDatum(actual);need(hex(datum.hash.bytes)===o.datumHash,'Inline datum hash mismatch');
  }else need(!o.datumHash,'Hash-only datum unsupported');
  return L.makeTxInput(o.ref,L.makeTxOutput(L.makeShelleyAddress(o.address),value(o),datum));
}
export function reviewedProvider(snapshot){
  const rows=new Map(Object.entries(snapshot.utxos).map(([k,o])=>{need(k===o.ref,'UTxO key mismatch');return [k,{raw:o,input:utxo(o)}]}));
  return {parameters:networkParams(snapshot.protocol,snapshot.network,snapshot.tip),get(ref){need(rows.has(ref),'Unknown reviewed UTxO '+ref);return rows.get(ref)},submitTx(){throw Error('Submission disabled')}};
}
export async function buildUnsigned(snapshot){
  const {request:r,script,network}=snapshot;need(['lock','spend','mint'].includes(r.kind),'Unsupported transaction kind');
  need(isHex(script.script)&&isHex(script.hash,56),'Invalid script identity');
  const decoder={PlutusV1:U.decodeUplcProgramV1FromCbor,PlutusV2:U.decodeUplcProgramV2FromCbor,PlutusV3:U.decodeUplcProgramV3FromCbor}[script.type];need(decoder,'Unsupported Plutus version');
  const program=decoder(script.script);need(hex(program.hash())===script.hash,'Helios script hash mismatch; use CLI');
  const p=reviewedProvider(snapshot),fund=r.inputs.map(x=>p.get(x));need(fund.length&&fund.every(x=>x.raw.address===r.change&&x.raw.datum===undefined&&!x.raw.datumHash),'Invalid funding');
  const b=makeTxBuilder({isMainnet:false});
  // Explicit funding inputs guarantee the chosen collateral is never selected as funding.
  b.spendUnsafe(fund.map(x=>x.input));
  if(r.kind!=='lock'){
    const col=p.get(r.collateral);need(!r.inputs.includes(r.collateral)&&col.raw.address===r.change&&!Object.keys(col.raw.assets||{}).length&&col.raw.datum===undefined,'Separate pure-ADA collateral required');
    b.addCollateral(col.input);b.attachUplcProgram(program);
  }
  if(r.kind==='lock'){
    const a=L.makeShelleyAddress(false,L.makeValidatorHash(script.hash));need(a.toBech32()===snapshot.scriptAddress,'Script address mismatch');
    b.payUnsafe(a,value(r),L.makeInlineTxOutputDatum(encodeData(r.datum)));
  }
  if(r.kind==='spend'){
    const x=p.get(r.scriptInput);need(x.raw.address===snapshot.scriptAddress&&x.raw.datum!==undefined,'Invalid script input');
    b.spendUnsafe(x.input,encodeData(r.redeemer));
  }
  if(r.kind==='mint'){
    const tokens=Object.entries(r.mint).map(([name,n])=>{need(isHex(name)&&name.length<=64&&int(n)!==0n,'Invalid mint');return [name,int(n)]});
    b.mintPolicyTokensUnsafe(L.makeMintingPolicyHash(script.hash),tokens,encodeData(r.redeemer));
  }
  for(const o of r.outputs||[])b.payUnsafe(L.makeShelleyAddress(o.address),value(o),o.datum===undefined?undefined:L.makeInlineTxOutputDatum(encodeData(o.datum)));
  b.addSigners(...r.signers.map(x=>L.makePubKeyHash(x)));
  if(r.validFrom!==undefined)b.validFromSlot(int(r.validFrom));
  if(r.validUntil!==undefined)b.validToSlot(int(r.validUntil));
  const tx=await b.build({changeAddress:L.makeShelleyAddress(r.change),spareUtxos:[],networkParams:p.parameters,throwBuildPhaseScriptErrors:true});
  const cbor=hex(tx.toCbor()),txid=hex(tx.id().bytes);
  need(isHex(cbor)&&isHex(txid,64),'Invalid SDK result');
  return {engine:'helios',sdkVersion:SDK_VERSION,network,kind:r.kind,cbor,txid};
}
