const fs=require("node:fs"),path=require("node:path");
const dir=__dirname;
const langs=["english","chinese","finnish","french","korean","japanese","spanish","brazilian","german","russian","arabic","hindi","bengali","indonesian","vietnamese"];
const files=["Default.isl","ChineseSimplified.isl","Finnish.isl","French.isl","Korean.isl","Japanese.isl","Spanish.isl","BrazilianPortuguese.isl","German.isl","Russian.isl","Arabic.isl","Hindi.islu","Bengali.islu","Indonesian.isl","Vietnamese.isl"];
const out=["; Generated from setup-messages.psv by build-setup.cjs.","[Languages]"];
for(const [i,l] of langs.entries()){
 const f=files[i],src=i===0?"compiler:"+f:fs.existsSync(path.join(dir,"inno",f))?"localization\\inno\\"+f:"compiler:Languages\\"+f;
 out.push('Name: "'+l+'"; MessagesFile: "'+src+'"');
}
out.push("[CustomMessages]");
const keys=new Set();
for(const line of fs.readFileSync(path.join(dir,"setup-messages.psv"),"utf8").trim().split(/\r?\n/)){
 if(line.startsWith("#"))continue;
 const [key,...values]=line.split("|");
 if(values.length!==langs.length||values.some(s=>!s.trim())||keys.has(key))throw Error("Invalid message "+key);
 keys.add(key);
 for(const [i,l] of langs.entries())out.push(l+"."+key+"="+values[i]);
}
out.push("[Messages]");
const compat = ["hindi","bengali","vietnamese","chinese","indonesian"];
for (const row of fs.readFileSync(path.join(dir,"setup-compat.psv"),"utf8").trim().split(/\r?\n/)){
 if(row.startsWith("#"))continue;
 const [names,...values]=row.split("|");
 if(![2,3,5].includes(values.length)||values.some(v=>!v))throw Error("Invalid compatibility row "+names);
 const tokens=s=>(s.match(/%[1-9n]|\[\w+\]/g)||[]).sort().join("|");
 if(values.some(v=>tokens(v)!==tokens(values[0])))throw Error("Compatibility placeholders: "+names);
 for(const name of names.split(","))values.forEach((v,i)=>out.push(compat[i]+"."+name+"="+v));
}
const target=path.join(dir,"setup-generated.iss"),content="\uFEFF"+out.join("\n")+"\n";
if(process.argv.includes("--check")){if(fs.readFileSync(target,"utf8")!==content)throw Error("Rebuild setup languages");}else fs.writeFileSync(target,content);
console.log(langs.length+" installer languages; "+keys.size+" custom messages each.");
