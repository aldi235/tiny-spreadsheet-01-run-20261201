import fs from'node:fs';
const e=process.env,I=e.MAKEFUN_INPUT_DIR||'/input',O=e.MAKEFUN_OUTPUT_DIR||'/output';
const[V,D,R,A,U,C,M]=['#VALUE!','#DIV/0!','#REF!','#N/A','#NUM!','#CIRC!','#NAME?'].map(e=>({e})),Th=e=>{throw e};
const TOK=/\s*(?:(\d+(\.\d+)?)|("([^"]|"")*")|(\$?[A-Z]\$?\d+(:\$?[A-Z]\$?\d+)?)|([A-Za-z_][\w.]*)|(<>|<=|>=|.))/y;
const at=s=>[s.charCodeAt(0)-64,+s.slice(1)];
function parse(src){
const ts=[];let m;TOK.lastIndex=0;
while((m=TOK.exec(src)))ts.push(m);
let i=0;
const op=v=>ts[i]?.[8]===v;
const bin=(n,o)=>()=>{let a=n();while(o.includes(ts[i]?.[8]))a=[5,ts[i++][8],a,n()];return a};
const prim=()=>{
const t=ts[i++];
if(t[1]||t[3])return[0,t[1]?+t[1]:t[3].slice(1,-1).replaceAll('""','"')];
if(t[5]){const[p,q=p]=t[5].replace(/\$/g,'').split(':').map(at);return[1,[Math.min(p[0],q[0]),Math.min(p[1],q[1]),Math.max(p[0],q[0]),Math.max(p[1],q[1])],p===q]}
if(t[7]){const w=t[7].toUpperCase();
if(op('(')){const a=[];for(i++;!op(')');op(',')&&i++)a.push(cmp());i++;return[2,w,a]}
return[0,w==='TRUE'?true:w==='FALSE'?false:M]}
const e=cmp();return i++,e};
const un=()=>op('-')||op('+')?[3,ts[i++][8],un()]:prim();
const pc=()=>{let a=un();for(;op('%');i++)a=[4,a];return a};
let cmp=pc;for(const o of['^','*/','+-','&','=<><><=>='])cmp=bin(cmp,o);
return cmp()}
const NR=/^ *([+-]?\d*\.?\d+([eE][+-]?\d+)?) *(%?) *$/;
const N=v=>typeof v==='number'?v:v===null?0:typeof v==='boolean'?(v?1:0):(m=>m?m[1]/(m[3]?100:1):Th(V))(NR.exec(v));
const T=v=>typeof v==='string'?v:v===null?'':typeof v==='boolean'?(v?'TRUE':'FALSE'):v===0?'0':+v.toPrecision(15)+'';
const B=v=>typeof v==='boolean'?v:v===null?false:typeof v==='number'?v!==0:(u=>u==='TRUE'?true:u==='FALSE'?false:Th(V))(v.toUpperCase());
const fin=x=>isFinite(x)?x:Th(U);
const rk=v=>typeof v==='number'?0:typeof v==='string'?1:2;
const z=(v,w)=>v===null?[0,'',false][rk(w)]:v;
const ord=(a,b)=>{a=z(a,b);b=z(b,a);const x=rk(a),y=rk(b);if(x-y)return x<y?-1:1;if(x===1)return(a=a.toLowerCase())<(b=b.toLowerCase())?-1:a>b?1:0;return a<b?-1:a>b?1:0};
const rc=n=>n[0]===1?n[1]:null;
const cn=(a,l,h)=>a.length<l||a.length>h;
function wb(text){
const cells=new Map(),L=[];
for(const line of text.split('\n'))if(line){
const[f,s]=line.split('\t'),[c,r]=at(f),x={};
if(s[0]==='='){x.a=parse(s.slice(1));L.push(f)}else x.v=s[0]==="'"?s.slice(1):s==='TRUE'?true:s==='FALSE'?false:/^-?\d+\.?\d*$/.test(s)?+s:s;
cells.set(r*32+c,x)}
const get=(c,r)=>{const x=cells.get(r*32+c);if(!x)return null;if(!x.a||x.v!==undefined)return x.v;if(x.b)throw C;x.b=1;try{x.v=ev(x.a)??0}finally{x.b=0}return x.v};
const Z=n=>Math.trunc(N(ev(n)));
const all=(q,s)=>{const o=[];let e=0;for(let r=q[1],c;r<=q[3];r++)for(c=q[0];c<=q[2];c++){if(cells.get(r*32+c)?.b)throw C;try{o.push(get(c,r))}catch(f){if(s)continue;if(!e)e=f}}if(e)throw e;return o};
const nums=a=>{const o=[];for(const n of a){const q=rc(n);if(q){for(const v of all(q))if(typeof v==='number')o.push(v)}else o.push(N(ev(n)))}return o};
const look=(v,l,t)=>{let f=-1;for(let k=0;k<l.length;k++){const x=l[k];if(x===null||rk(x)-rk(v))continue;const o=ord(x,v);if(!t){if(!o)return k;continue}if(t>0?o<=0:o>=0)f=k;else break}return f};
const W=f=>a=>f(nums(a));
const F={
SUM:W(x=>fin(x.reduce((s,v)=>s+v,0))),
AVERAGE:W(x=>x.length?fin(x.reduce((s,v)=>s+v,0)/x.length):Th(D)),
MIN:W(x=>x.length?Math.min(...x):0),
MAX:W(x=>x.length?Math.max(...x):0),
COUNT:a=>{let n=0;for(const x of a){const q=rc(x);if(q){for(const v of all(q,1))if(typeof v==='number')n++}else try{const v=ev(x);if(typeof v!=='object'&&typeof v!=='string')n++;else if(typeof v==='string')try{N(v);n++}catch(e){}}catch(e){}}return n},
IF:a=>{if(cn(a,2,3))throw V;const c=B(ev(a[0]));return c?ev(a[1]):a.length===3?ev(a[2]):false},
VLOOKUP:a=>{if(cn(a,3,4))throw V;const v=ev(a[0]);if(v===null)throw A;const q=rc(a[1]);if(!q)throw V;const c=Z(a[2]),p=a.length===4?B(ev(a[3])):true;if(c<1)throw V;if(c>q[2]-q[0]+1)throw R;const k=look(v,all([q[0],q[1],q[0],q[3]],1),p?1:0);if(k<0)throw A;return get(q[0]+c-1,q[1]+k)},
INDEX:a=>{if(cn(a,2,3))throw V;const q=rc(a[0]);if(!q)throw V;let r=Z(a[1]),c=1;if(a.length===3)c=Z(a[2]);else if(q[1]===q[3]&&q[2]>q[0]){c=r;r=1}if(r<1||c<1)throw V;if(r>q[3]-q[1]+1||c>q[2]-q[0]+1)throw R;return get(q[0]+c-1,q[1]+r-1)},
MATCH:a=>{if(cn(a,2,3))throw V;const v=ev(a[0]);if(v===null)throw A;const q=rc(a[1]);if(!q)throw V;let t=1;if(a.length===3)t=Math.sign(Z(a[2]));if(q[1]!==q[3]&&q[0]!==q[2])throw A;const k=look(v,all(q,1),t);if(k<0)throw A;return k+1},
CONCAT:a=>{let s='';for(const n of a){const q=rc(n);for(const v of q?all(q):[ev(n)])s+=T(v)}return s},
LEFT:a=>side(a,1),RIGHT:a=>side(a,0),
LEN:a=>{if(cn(a,1,1))throw V;return T(ev(a[0])).length},
DATE:a=>{if(cn(a,3,3))throw V;const y=Z(a[0]),m=Z(a[1]),d=Z(a[2]);if(y<1900||y>9999)throw U;const s=Date.UTC(y,m-1,d)/864e5+25569;return s>=61&&s<=2958465?s:Th(U)},
YEAR:a=>part(a,0),MONTH:a=>part(a,1),DAY:a=>part(a,2)};
function side(a,l){if(cn(a,1,2))throw V;const t=T(ev(a[0]));const n=a[1]?Z(a[1]):1;if(n<0)throw V;return l?t.slice(0,n):t.slice(t.length-n)}
function part(a,k){if(cn(a,1,1))throw V;let n=Math.floor(N(ev(a[0])));if(n<61||n>2958465)throw U;const d=new Date((n-25569)*864e5);return+d.toISOString().slice(0,10).split('-')[k]}
function bin(o,a,b){
if(o==='&')return T(a)+T(b);
if('<=>'.includes(o[0])){const c=ord(a,b);return eval('c'+(o==='='?'==':o==='<>'?'!=':o)+'0')}
const x=N(a),y=N(b),p=o==='+'?x+y:o==='-'?x-y:o==='*'?x*y:o==='/'?x/y:x**y;
return o==='/'?y===0?Th(D):fin(p):o==='^'&&x===0?(y===0?Th(U):y<0?Th(D):fin(p)):p!==p?Th(U):fin(p)}
function ev(n){const k=n[0];
if(k===0)return n[1]===M?Th(M):n[1];
if(k===1){if(!n[2])throw V;return get(n[1][0],n[1][1])}
if(k===3){const v=ev(n[2]);return n[1]==='+'?v:-N(v)||0}
if(k===4)return N(ev(n[1]))/100;
if(k===2){const f=F[n[1]];if(!f)throw M;return f(n[2])}
return bin(n[1],ev(n[2]),ev(n[3]))}
return L.map(r=>{const[c,rr]=at(r);let v;try{v=get(c,rr)}catch(e){v=e}return r+'\t'+(v&&v.e?v.e:v===true?'TRUE':v===false?'FALSE':typeof v==='string'?JSON.stringify(v):v+'')+'\n'}).join('')}
for(const id of fs.readdirSync(I)){
const t=fs.readFileSync(I+'/'+id+'/workbook.txt','utf8');
fs.mkdirSync(O+'/'+id,{recursive:true});
let o;
try{o=wb(t)}catch{o=t.split('\n').filter(l=>l.includes('\t=')).map(l=>l.split('\t')[0]+'\t0\n').join('')}
fs.writeFileSync(O+'/'+id+'/values.txt',o)}
