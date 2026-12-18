// Genuine SDK, synthetic public UTxOs and protocol parameters. No live network.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import * as L from '@helios-lang/ledger';
import * as U from '@helios-lang/uplc';
import {buildUnsigned,dataCbor,hex} from './runtime.mjs';
const D=L.DEFAULT_NETWORK_PARAMS();
const protocol={collateralPercentage:D.collateralPercentage,costModels:{PlutusV1:D.costModelParamsV1,PlutusV2:D.costModelParamsV2,PlutusV3:D.costModelParamsV3},executionUnitPrices:{priceSteps:D.exCpuFeePerUnit,priceMemory:D.exMemFeePerUnit},maxCollateralInputs:D.maxCollateralInputs,maxTxExecutionUnits:{steps:D.maxTxExCpu,memory:D.maxTxExMem},maxTxSize:D.maxTxSize,minFeeRefScriptCostPerByte:D.refScriptsFeePerByte,stakeAddressDeposit:D.stakeAddrDeposit,txFeeFixed:D.txFeeFixed,txFeePerByte:D.txFeePerByte,utxoCostPerByte:D.utxoDepositPerByte};
const unit={constructor:0,fields:[]};
const complex={constructor:130,fields:[{int:-42},{list:[{bytes:'ab'}]},{map:[{k:{int:1},v:unit}]}]};
assert.equal(hex(U.decodeUplcData(dataCbor(complex)).toCbor()),dataCbor(complex));
assert.throws(()=>dataCbor({map:[{k:{int:1},v:unit},{k:{int:1},v:unit}]}));
const p=U.makeUplcProgramV3(U.makeUplcLambda({body:U.makeUplcConst({value:U.UNIT_VALUE})}));
const full=p.toCbor(),script=hex(full.slice(1)); // small fixture has one-byte outer bytestring header
const hash=hex(p.hash()),address=L.makeShelleyAddress(false,L.makePubKeyHash('11'.repeat(28))).toBech32(),scriptAddress=L.makeShelleyAddress(false,L.makeValidatorHash(hash)).toBech32();
const F='aa'.repeat(32)+'#0',C='bb'.repeat(32)+'#0',S='cc'.repeat(32)+'#0';
const funding={ref:F,address,lovelace:50000000,assets:{}},col={ref:C,address,lovelace:10000000,assets:{}},spend={ref:S,address:scriptAddress,lovelace:5000000,assets:{},datum:unit,datumHash:hex(L.makeInlineTxOutputDatum(U.decodeUplcData(dataCbor(unit))).hash.bytes)};
const base={network:'preprod',script:{type:'PlutusV3',script,hash},scriptAddress,protocol,tip:{slot:100000000},utxos:{[F]:funding}};
const r={inputs:[F],change:address,signers:[],validFrom:100000000,validUntil:100000500};
for(const kind of ['lock','spend','mint']){
 const snap=structuredClone(base);
 snap.request={...r,kind,...(kind==='lock'?{lovelace:3000000,assets:{},datum:complex}:{collateral:C,redeemer:unit,outputs:[{address,lovelace:3000000,assets:kind==='mint'?{[hash+'.ab']:2}:{}}],...(kind==='spend'?{scriptInput:S}:{mint:{ab:2}})})};
 if(kind!=='lock')snap.utxos[C]=col;if(kind==='spend')snap.utxos[S]=spend;
 const result=await buildUnsigned(snap);console.log(kind+' SDK build OK '+result.txid);fs.writeFileSync(process.argv[2]+'/'+kind+'.json',JSON.stringify({snapshot:snap,result}));
}
