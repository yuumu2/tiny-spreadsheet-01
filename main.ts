import{readdirSync as ls,readFileSync as read,mkdirSync as mkdir,writeFileSync as write}from'node:fs'
const V='#VALUE!',N='#NUM!',D='#DIV/0!',R='#REF!',A='#N/A',C='#CIRC!',K='#NAME?'
const S=Symbol,err=x=>typeof x==='symbol',fail=x=>{throw S(x)},ok=x=>{if(err(x))throw x;return x}
const num=x=>{
if(typeof x!='string')return +x
x=x.trim()
if(!/^[+-]?(?:\d+(?:\.\d+)?|\.\d+)(?:e[+-]?\d+)?%?$/i.test(x))fail(V)
return x.endsWith('%')?+x.slice(0,-1)/100:+x
}
const txt=x=>x===null?'':typeof x==='number'?String(+x.toPrecision(15)):typeof x==='boolean'?x?'TRUE':'FALSE':x
const bool=x=>{
if(typeof x!='string')return !!x
x=x.toUpperCase()
if(/^(TRUE|FALSE)$/.test(x))return x==='TRUE'
fail(V)
}
const finite=x=>Number.isFinite(x)?x:fail(N),int=x=>Math.trunc(num(x))
const ref=/^\$?[A-Z]\$?[1-9]\d{0,2}$/,addr=s=>{s=s.replaceAll('$','');return +s.slice(1)*26+s.charCodeAt(0)-65}
const label=i=>String.fromCharCode(65+i%26)+Math.floor(i/26)
const ops=['= <> < > <= >=','&','+ -','* /','^'].map(s=>s.split(' '))
function parse(s){
const t=s.match(/"(?:[^"]|"")*"|\d+(?:\.\d+)?|\$?[a-z_][a-z_0-9]*(?:\$\d+)?|<>|<=|>=|[^ ]/gi)
let i=0
function atom(){
 const a=t[i++]
 if(a==='+'||a==='-')return ['u',a,atom()]
 if(a==='('){const b=expr(0);i++;return b}
 if(t[i]==='('){
  i++;const args=[]
  if(t[i]!==')')do{args.push(expr(0))}while(t[i++]===',')
  else i++
  return ['f',a.toUpperCase(),...args]
 }
 if(ref.test(a)){
  const x=addr(a),r=t[i]===':',y=r?(i++,addr(t[i++])):x
  return ['r',Math.min(x%26,y%26),Math.min(x/26|0,y/26|0),Math.max(x%26,y%26),Math.max(x/26|0,y/26|0),r]
 }
 return ['v',a[0]==='"'?a.slice(1,-1).replaceAll('""','"'):/^\d/.test(a)?+a:a==='TRUE'?true:a==='FALSE'?false:S(K)]
}
function expr(p){
 if(p===5){
  let a=atom()
  while(t[i]==='%'){i++;a=['u','%',a]}
  return a
 }
 let a=expr(p+1)
 while(ops[p].includes(t[i]))a=['b',t[i++],a,expr(p+1)]
 return a
}
return expr(0)
}
function* cells([,x,y,z,w]){
for(;y<=w;y++)for(let c=x;c<=z;c++)yield y*26+c
}
function* edges(a){
if(a[0]==='r')yield* cells(a)
else for(const b of a.slice(2))yield* edges(b)
}
const ty=x=>typeof x==='number'?0:typeof x==='string'?1:2,z=[0,'',false]
function cmp(a,b){
a=a??z[ty(b)]
b=b??z[ty(a)]
if(ty(a)!==ty(b))return ty(a)-ty(b)
if(typeof a==='string'){a=a.toLowerCase();b=b.toLowerCase()}
return +(a>b)-+(a<b)
}
const months=[0,31,59,90,120,151,181,212,243,273,304,334]
const floor=Math.floor
const leap=y=>y%4===0&&(y%100!==0||y%400===0)
const year=y=>{const n=y-1;return 365*n+floor(n/4)-floor(n/100)+floor(n/400)-693594}
const date=(y,m)=>year(y)+months[m]+ +(m>1&&leap(y))
const serial=n=>n>=61&&n<=2958465?n:fail(N)
const ar={IF:23,VLOOKUP:34,INDEX:23,MATCH:23,LEFT:12,RIGHT:12,LEN:11,DATE:33,YEAR:11,MONTH:11,DAY:11}
function* ev([k,o,...args]){
const [a,b,c,d]=args,l=args.length
if(k==='v')return ok(o)
if(k==='r')return d?fail(V):ok(yield a*26+o)
if(k==='u'){
 const x=yield* ev(a)
 return o==='+'?x:o==='-'?-num(x):num(x)/100
}
if(k==='b'){
 let x=yield* ev(a)
 if(o==='&')return txt(x)+txt(yield* ev(b))
 if(ops[0].includes(o)){
  const c=cmp(x,yield* ev(b))
  return [!c,!!c,c<0,c>0,c<=0,c>=0][ops[0].indexOf(o)]
 }
 x=num(x);const y=num(yield* ev(b))
 if(o==='/'&&!y)fail(D)
 if(o==='^'&&!x&&y<=0)fail(y?D:N)
 return finite(o==='+'?x+y:o==='-'?x-y:o==='*'?x*y:o==='/'?x/y:Math.pow(x,y))
}
if(/^(SUM|AVERAGE|MIN|MAX|COUNT|CONCAT)$/.test(o)){
 if(!l)fail(V)
 const ct=o==='COUNT',cc=o==='CONCAT'
 let n=0,s=0,t=''
 const add=(v,r)=>{
  if(ct){n+=+(typeof v==='number'||!r&&v!==null&&(num(v),true));return}
  ok(v)
  if(cc){t+=txt(v);return}
  if(r&&typeof v!=='number')return
  v=num(v)
  s=o==='MIN'?n?Math.min(s,v):v:o==='MAX'?n?Math.max(s,v):v:s+v
  n++
 }
 for(const x of args){
  if(x[0]==='r')for(const id of cells(x))add(yield id,true)
  else if(ct){try{add(yield* ev(x),false)}catch{}}
  else add(yield* ev(x),false)
 }
 return ct?n:cc?t:o==='AVERAGE'?n?finite(s)/n:fail(D):finite(s)
}
const n=ar[o]
if(!(l>=(n/10|0)&&l<=n%10))fail(n?V:K)
if(o==='IF')return bool(yield* ev(a))?yield* ev(b):l===3?yield* ev(c):false
if(o==='INDEX'||o==='MATCH'||o==='VLOOKUP'){
 const ix=o==='INDEX',m=o==='MATCH',v=ix?null:yield* ev(a),r=ix?a:b
 if(!ix&&v===null)fail(A)
 if(r[0]!=='r')fail(V)
 const [,x,y,z,w]=r,h=w-y+1,u=z-x+1
 let row=1,col=1
 if(ix){
  row=int(yield* ev(b))
  if(l===3)col=int(yield* ev(c))
  else if(h===1&&u>1){col=row;row=1}
 }else if(!m)col=int(yield* ev(c))
 if(!ix){
  const mode=m?l===3?Math.sign(int(yield* ev(c))):1:l===4?+bool(yield* ev(d)):1
  if(m&&h>1&&u>1)fail(A)
  if(col<1||col>u)fail(col<1?V:R)
  let j=0,found=0
  for(const id of cells(m?r:['r',x,y,x,w])){
   j++
   const q=yield id
   if(q===null||typeof q!==typeof v)continue
   const c=cmp(q,v)
   if(!mode){if(!c){found=j;break}}
   else if(c*mode>0)break
   else found=j
  }
  if(!found)fail(A)
  if(m)return found
  row=found
 }
 if(row<1||col<1)fail(V)
 if(row>h||col>u)fail(R)
 return ok(yield (y+row-1)*26+x+col-1)
}
let v=yield* ev(a)
if(o==='LEN')return txt(v).length
if(o==='LEFT'||o==='RIGHT'){
 const s=txt(v),n=b?int(yield* ev(b)):1
 if(n<0)fail(V)
 return o==='LEFT'?s.slice(0,n):s.slice(Math.max(0,s.length-n))
}
if(o==='DATE'){
 const y=int(v),m=int(yield* ev(b))-1,d=int(yield* ev(c)),q=floor(m/12)
 if(y<1900||y>9999)fail(N)
 return serial(date(y+q,m-q*12)+d)
}
v=serial(floor(num(v)))
let y=1900+floor(v/365.2425)
while(year(y)>=v)y--
while(year(y+1)<v)y++
let m=0
while(m<11&&date(y,m+1)<v)m++
return o==='YEAR'?y:o==='MONTH'?m+1:v-date(y,m)
}
const {MAKEFUN_INPUT_DIR:I='/input',MAKEFUN_OUTPUT_DIR:O='/output'}=process.env
for(const id of ls(I)){
const f=new Map(),v=[]
for(const line of read(I+'/'+id+'/workbook.txt','utf8').split('\n')){
 if(!line)continue
 const [r,s]=line.split('\t'),i=addr(r)
 if(s[0]=='=')f.set(i,parse(s.slice(1)))
 else v[i]=s[0]=="'"?s.slice(1):s=='TRUE'?true:s=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s
}
const idx=[],stack=[]
let count=0
for(const root of f.keys()){
 if(root in idx)continue
 const todo=[]
 const push=i=>{const n=idx[i]=count++;stack.push(i);todo.push([i,n,edges(f.get(i))])}
 push(root)
 while(todo.length){
  const t=todo.at(-1),[i,n,g]=t,j=g.next()
  if(!j.done){
   const k=j.value
   if(!f.has(k))continue
   if(!(k in idx))push(k)
   else{t[1]=Math.min(n,idx[k]);if(i===k)v[i]=S(C)}
  }else{
   todo.pop()
   if(n===idx[i]){
    const cycle=stack.at(-1)!==i
    let k
    do{
     k=stack.pop();idx[k]=Infinity
     if(cycle)v[k]=S(C)
    }while(k!==i)
   }
   if(todo.length)todo.at(-1)[1]=Math.min(todo.at(-1)[1],n)
  }
 }
}
let out=''
for(const i of f.keys()){
 const todo=i in v?[]:[[i,ev(f.get(i))]]
 let x
 while(todo.length){
  const [k,g]=todo.at(-1)
  let r
  try{r=g.next(x)}catch(e){if(!err(e))throw e;r={done:1,value:e}}
  if(r.done){x=r.value;v[k]=x;todo.pop()}
  else if(r.value in v||!f.has(r.value))x=v[r.value]??null
  else todo.push([r.value,ev(f.get(r.value))])
 }
 x=v[i]
 out+=label(i)+'\t'+(err(x)?x.description:typeof x=='string'?JSON.stringify(x):typeof x=='boolean'?txt(x):String(x??0))+'\n'
}
const dir=O+'/'+id
mkdir(dir,{recursive:true})
write(dir+'/values.txt',out)
}
