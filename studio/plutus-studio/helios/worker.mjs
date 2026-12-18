import fs from 'node:fs';
import {SDK_VERSION,buildUnsigned,dataCbor} from './runtime.mjs';
const read=p=>JSON.parse(fs.readFileSync(p,'utf8'));
try{
  for(const [name,version] of Object.entries({'tx-utils':SDK_VERSION,ledger:'0.7.24',uplc:'0.7.20'})){
    if(read(new URL('./node_modules/@helios-lang/'+name+'/package.json',import.meta.url)).version!==version)throw Error('Wrong Helios package version: '+name);
  }
  if(process.argv[2]==='check'){
    const d=dataCbor({constructor:0,fields:[{int:42},{list:[{bytes:'abcd'}]},{map:[{k:{int:1},v:{bytes:'01'}}]}]});
    if(!d.startsWith('d879'))throw Error('Unexpected constructor encoding');
    console.log('Helios SDK '+SDK_VERSION+' imported; recursive codec check passed. Live node build not established.');
  }else if(process.argv[2]==='build'&&process.argv.length===5){
    const r=await buildUnsigned(read(process.argv[3]));
    fs.writeFileSync(process.argv[4],JSON.stringify(r,null,2),{mode:0o600,flag:'wx'});
    console.log('Helios unsigned transaction constructed: '+r.txid);
  }else throw Error('Use check or build INPUT OUTPUT');
}catch(e){console.error('HELIOS_RUNTIME_ERROR: '+(e?.stack||String(e)));process.exitCode=1}
