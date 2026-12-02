import{mkdirSync,readdirSync,readFileSync,writeFileSync}from'node:fs';
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output',V={e:'#VALUE!'},NA={e:'#N/A'},NM={e:'#NUM!'},RF={e:'#REF!'},DV={e:'#DIV/0!'},CI={e:'#CIRC!'},NE={e:'#NAME?'};
const isE=v=>v!==null&&typeof v==='object'&&'e' in v,isN=v=>typeof v==='number',isS=v=>typeof v==='string',isB=v=>typeof v==='boolean',fin=x=>Number.isFinite(x)?x:NM,wh=v=>isE(v)?v:Math.trunc(v),cnt=(a,l,h)=>a.length>=l&&a.length<=h;
const NT=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/,toNum=v=>isN(v)?v:v===null?0:isE(v)?v:isB(v)?(v?1:0):(m=>m===null?V:m[2]?+m[1]/100:+m[1])(NT.exec(v)),toText=v=>isS(v)?v:v===null?'':isE(v)?v:isB(v)?(v?'TRUE':'FALSE'):String(Number(v.toPrecision(15))),toBool=v=>isB(v)?v:isE(v)?v:v===null?false:isN(v)?v!==0:(u=>u==='TRUE'?true:u==='FALSE'?false:V)(v.toUpperCase());
const rk=v=>isN(v)?0:isS(v)?1:2,df=v=>isN(v)?0:isS(v)?'':false,cmp=(a,b)=>a<b?-1:a>b?1:0,order=(a,b)=>rk(a)!==rk(b)?cmp(rk(a),rk(b)):rk(a)===1?cmp(a.toLowerCase(),b.toLowerCase()):cmp(a,b),look=(v,list,t)=>{let f=-1;for(let k=0;k<list.length;k++){const x=list[k];if(x===null||isE(x)||rk(x)!==rk(v))continue;const o=order(x,v);if(t===0){if(o===0)return k;}else if(t===1?o<=0:o>=0)f=k;else break;}return f;};
const CM={'=':o=>o===0,'<>':o=>o!==0,'<':o=>o<0,'>':o=>o>0,'<=':o=>o<=0,'>=':o=>o>=0},arith=(op,x,y)=>op==='+'?fin(x+y):op==='-'?fin(x-y):op==='*'?fin(x*y):op==='/'?(y===0?DV:fin(x/y)):x===0&&y===0?NM:x===0&&y<0?DV:(p=>Number.isNaN(p)?NM:fin(p))(Math.pow(x,y)),binary=(op,a,b)=>op==='&'?(s=>isE(s)?s:(t=>isE(t)?t:s+t)(toText(b)))(toText(a)):CM[op]?(isE(a)?a:isE(b)?b:CM[op](order(a===null?df(b):a,b===null?df(a):b))):(x=>isE(x)?x:(y=>isE(y)?y:arith(op,x,y))(toNum(b)))(toNum(a));
const TOK=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![A-Za-z0-9_.(])|([A-Za-z_][A-Za-z0-9_.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y,co=s=>[s.charCodeAt(0)-64,+s.slice(1)];
function parse(src){
const ts=[];let m;TOK.lastIndex=0;
while(TOK.lastIndex<src.length&&(m=TOK.exec(src)))ts.push(m);
let i=0;
const op=v=>ts[i]?.[5]===v,bin=(next,ops)=>()=>{let a=next();while(ts[i]&&ops.includes(ts[i][5]))a=['b',ts[i++][5],a,next()];return a;};
const prim=()=>{
const t=ts[i++];
if(t[1])return['l',+t[1]];
if(t[2])return['l',t[2].slice(1,-1).replaceAll('""','"')];
if(t[3]){
const[p,q]=t[3].replaceAll('$','').split(':').map(co);
return q===undefined?['r',p[0],p[1]]:['g',Math.min(p[0],q[0]),Math.min(p[1],q[1]),Math.max(p[0],q[0]),Math.max(p[1],q[1])];
}
if(t[4]){
const w=t[4].toUpperCase(),args=[];
if(!op('('))return w==='TRUE'?['l',true]:w==='FALSE'?['l',false]:['l',NE];
for(i++;!op(')');op(',')&&i++)args.push(cmp());
i++;
return['f',w,args];
}
const e=cmp();i++;return e;
};
const un=()=>{let a=op('-')||op('+')?['n',ts[i++][5],un()]:prim();while(op('%'))i++,a=['n','%',a];return a;};
const cmp=bin(bin(bin(bin(bin(un,['^']),['*','/']),['+','-']),['&']),['=','<>','<','>','<=','>=']);
return cmp();
}
function wb(text){
const cells=new Map(),refs=[];
for(const line of text.split('\n')){
if(!line)continue;
const[ref,s]=line.split('\t'),[c,r]=co(ref);
if(s[0]==='='){cells.set(r*32+c,{a:parse(s.slice(1))});refs.push(ref);}
else if(s!=='')cells.set(r*32+c,{v:s[0]==="'"?s.slice(1):s==='TRUE'?true:s==='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s});
}
const circ=new Set(),on=new Set(),stk=[];
// Re-entering a cell mid-evaluation marks the stack segment from it up as circular; the mark sticks.
function cv(c,r){
const k=r*32+c,x=cells.get(k);
if(x===undefined)return null;
if(x.a===undefined)return x.v;
if(circ.has(k))return CI;
if(on.has(k)){for(let j=stk.indexOf(k);j<stk.length;j++)circ.add(stk[j]);return CI;}
if(x.v===undefined){on.add(k);stk.push(k);x.v=ev(x.a)??0;stk.pop();on.delete(k);}
return x.v;
}
const rect=n=>n[0]==='g'?n.slice(1):n[0]==='r'?[n[1],n[2],n[1],n[2]]:null,cs=n=>{const q=rect(n),o=[];for(let r=q[1];r<=q[3];r++)for(let c=q[0];c<=q[2];c++)o.push(cv(c,r));return o;},nums=args=>{const o=[];for(const a of args){if(rect(a))for(const v of cs(a)){if(isE(v))return v;if(isN(v))o.push(v);}else{const v=toNum(ev(a));if(isE(v))return v;o.push(v);}}return o;},sum=xs=>xs.reduce((s,x)=>s+x,0),agg=f=>a=>{const xs=nums(a);return isE(xs)?xs:f(xs);},side=(a,l)=>!cnt(a,1,2)?V:(t=>isE(t)?t:(n=>isE(n)?n:n<0?V:l?t.slice(0,n):n===0?'':t.slice(-n))(a.length===2?wh(toNum(ev(a[1]))):1))(toText(ev(a[0]))),la=a=>(v=>isE(v)?v:v===null?NA:(q=>q===null?V:[v,q])(rect(a[1])))(ev(a[0])),part=(a,k)=>!cnt(a,1,1)?V:(n=>isE(n)?n:(m=>m<61||m>2958465?NM:(d=>[d.getUTCFullYear(),d.getUTCMonth()+1,d.getUTCDate()][k])(new Date((m-25569)*864e5)))(Math.floor(n)))(toNum(ev(a[0])));
const F={
SUM:agg(xs=>fin(sum(xs))),
AVERAGE:agg(xs=>xs.length?fin(sum(xs)/xs.length):DV),
MIN:agg(xs=>xs.length?Math.min(...xs):0),
MAX:agg(xs=>xs.length?Math.max(...xs):0),
COUNT:a=>{let n=0;for(const x of a){if(rect(x))for(const v of cs(x))n+=isN(v)?1:0;else{const v=ev(x);n+=isN(v)||isB(v)||(isS(v)&&!isE(toNum(v)))?1:0;}}return n;},
IF:a=>!cnt(a,2,3)?V:(c=>isE(c)?c:c?ev(a[1]):a.length===3?ev(a[2]):false)(toBool(ev(a[0]))),
VLOOKUP:a=>!cnt(a,3,4)?V:(L=>isE(L)?L:(q=>{
const col=wh(toNum(ev(a[2])));
if(isE(col))return col;
const ap=a.length===4?toBool(ev(a[3])):true;
if(isE(ap))return ap;
return col<1?V:col>q[2]-q[0]+1?RF:(k=>k<0?NA:cv(q[0]+col-1,q[1]+k))(look(L[0],cs(['g',q[0],q[1],q[0],q[3]]),ap?1:0));
})(L[1]))(la(a)),
INDEX:a=>{
if(!cnt(a,2,3))return V;
const q=rect(a[0]);
if(!q)return V;
let row=wh(toNum(ev(a[1]))),col=a.length===3?wh(toNum(ev(a[2]))):1;
if(isE(row))return row;
if(isE(col))return col;
if(a.length===2&&q[1]===q[3]&&q[2]>q[0]){col=row;row=1;}
return row<1||col<1?V:row>q[3]-q[1]+1||col>q[2]-q[0]+1?RF:cv(q[0]+col-1,q[1]+row-1);
},
MATCH:a=>!cnt(a,2,3)?V:(L=>isE(L)?L:(q=>{
let t=a.length===3?wh(toNum(ev(a[2]))):1;
if(isE(t))return t;
t=Math.sign(t);
if(q[1]!==q[3]&&q[0]!==q[2])return NA;
const k=look(L[0],cs(a[1]),t);
return k<0?NA:k+1;
})(L[1]))(la(a)),
CONCAT:a=>{let s='';for(const x of a){const q=rect(x);for(const v of q?cs(x):[ev(x)]){const t=toText(v);if(isE(t))return t;s+=t;}}return s;},
LEFT:a=>side(a,1),
RIGHT:a=>side(a,0),
LEN:a=>!cnt(a,1,1)?V:(t=>isE(t)?t:t.length)(toText(ev(a[0]))),
DATE:a=>!cnt(a,3,3)?V:(p=>p.some(isE)?p.find(isE):p[0]<1900||p[0]>9999?NM:(s=>s>=61&&s<=2958465?s:NM)(Date.UTC(p[0],p[1]-1,p[2])/864e5+25569))(a.map(x=>wh(toNum(ev(x))))),
YEAR:a=>part(a,0),MONTH:a=>part(a,1),DAY:a=>part(a,2),
};
const ev=n=>n[0]==='l'?n[1]:n[0]==='r'?cv(n[1],n[2]):n[0]==='g'?V:n[0]==='n'?(n[1]==='+'?ev(n[2]):(x=>isE(x)?x:n[1]==='%'?x/100:x===0?0:-x)(toNum(ev(n[2])))):n[0]==='f'?(F[n[1]]?F[n[1]](n[2]):NE):binary(n[1],ev(n[2]),ev(n[3]));
const fmt=v=>isE(v)?v.e:isB(v)?(v?'TRUE':'FALSE'):isS(v)?JSON.stringify(v):v===null?'0':String(v);
return refs.map(ref=>ref+'\t'+fmt(cv(...co(ref)))+'\n').join('');
}
for(const id of readdirSync(I).sort())mkdirSync(O+'/'+id,{recursive:true}),writeFileSync(O+'/'+id+'/values.txt',wb(readFileSync(I+'/'+id+'/workbook.txt','utf8')));
