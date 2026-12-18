import fs from 'node:fs';
import * as sdk from '@lucid-evolution/lucid';
import {SDK_VERSION,buildUnsigned,dataCbor} from './runtime.mjs';
const json=(p)=>JSON.parse(fs.readFileSync(p,'utf8'));
try {
  const pkg=json(new URL('./node_modules/@lucid-evolution/lucid/package.json',import.meta.url));
  if(pkg.version!==SDK_VERSION)throw Error('Wrong Lucid SDK version: '+pkg.version);
  if(typeof sdk.Lucid!=='function'||typeof sdk.Constr!=='function'||typeof sdk.Data?.to!=='function'||typeof sdk.validatorToScriptHash!=='function')throw Error('Lucid SDK interface missing');
  if(process.argv[2]==='check'){
    const d=dataCbor(sdk,{constructor:0,fields:[{int:42},{list:[{bytes:'abcd'}]}]});
    if(sdk.Data.to(sdk.Data.from(d))!==d)throw Error('SDK codec roundtrip failed');
    console.log('Lucid SDK '+pkg.version+' import and codec roundtrip passed. Native transaction build not yet verified.');
  } else if(process.argv[2]==='build'&&process.argv.length===5){
    const result=await buildUnsigned(sdk,json(process.argv[3]));
    fs.writeFileSync(process.argv[4],JSON.stringify(result,null,2),{mode:0o600,flag:'wx'});
    console.log('Lucid unsigned transaction constructed: '+result.txid);
  } else throw Error('Use check or build INPUT OUTPUT');
} catch(e){console.error('LUCID_RUNTIME_ERROR: '+(e?.stack||String(e)));process.exitCode=1}
