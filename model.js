// Early payout -malli. Maaliodottamat ratkaistaan kertoimista, todennäköisyydet kalibroitu 19 362 otteluun (top 5 -sarjat 8/2014–12/2026, ilman jaksoa 3/2020–5/2021).
const EP=(()=>{
  let C=.04;const END=96,MA=.92,MB=1.11;                   // komissio; joukkueiden maalitahti 2 maalin johdon jälkeen (johtaja, takaa-ajaja)
  const BTTS_BIAS=.026,DRAW_BIAS=.016;                 // mallin tunnettu harha: toteuma/markkina − malli
  const FL=1.175/1.244,FH=1.358/1.244;                     // 95 %:n väli: P(johto 2, ei voita) suhteessa malliin
  const N=22,LF=[0];for(let i=1;i<80;i++)LF[i]=LF[i-1]+Math.log(i);
  const pois=(l,k)=>l<=1e-12?(k?0:1):Math.exp(k*Math.log(l)-l-LF[k]);
  function above(a,b,d){let s=0,c=0;const B=[];for(let j=0;j<N;j++){c+=pois(b,j);B.push(c)}for(let i=0;i<N;i++){const j=i-d-1;if(j>=0)s+=pois(a,i)*B[Math.min(j,N-1)]}return s}
  const over=(T,line)=>{let s=0;for(let k=0;k<line;k++)s+=pois(T,k);return 1-s},btts=(a,b)=>(1-Math.exp(-a))*(1-Math.exp(-b));
  const X=[0,15,30,45,60,75,90,96],Yc=[0,.1264,.2685,.4168,.6031,.7704,.9382,1]; // maalien toteutunut ajoitus
  const F=m=>{if(m<=0)return 0;if(m>=END)return 1;let i=1;while(X[i]<m)i++;return Yc[i-1]+(Yc[i]-Yc[i-1])*(m-X[i-1])/(X[i]-X[i-1])};
  const clock=m=>m>90.4?'90+'+Math.round(m-90):String(Math.max(1,Math.round(m)));

  // o: {L, D?, A?, line, O, G?}; kertoimet → {a,b,...}
  function fit(o){
    let pw=1/o.L;if(o.D&&o.A)pw/=1/o.L+1/o.D+1/o.A;const po=1/o.O;
    const two=(pw,po)=>{let lo=.05,hi=9;for(let i=0;i<44;i++){const m=(lo+hi)/2;over(m,o.line)<po?lo=m:hi=m}const T=(lo+hi)/2;lo=0;hi=1;for(let i=0;i<44;i++){const m=(lo+hi)/2;above(T*m,T*(1-m),0)<pw?lo=m:hi=m}const s=(lo+hi)/2;return[T*s,T*(1-s)]};
    let[a,b]=two(pw,po);const ok=Math.abs(above(a,b,0)-pw)<.004,g0=btts(a,b)+BTTS_BIAS;let used=false;
    if(o.G&&ok){                                       // BTTS tarkentaa jakoa pienellä painolla (painotettu pienin neliösumma)
      const pg=1/o.G-BTTS_BIAS,f=(a,b)=>[(above(a,b,0)-pw)/.006,(over(a+b,o.line)-po)/.010,(btts(a,b)-pg)/.018];
      for(let k=0;k<14;k++){const r=f(a,b),h=1e-4,p=f(a+h,b),q=f(a,b+h);let A=0,B=0,D=0,g=0,e=0;for(let i=0;i<3;i++){const u=(p[i]-r[i])/h,v=(q[i]-r[i])/h;A+=u*u;B+=u*v;D+=v*v;g+=u*r[i];e+=v*r[i]}const z=A*D-B*B||1e-9;a=Math.min(8,Math.max(.03,a-(g*D-e*B)/z));b=Math.min(8,Math.max(.03,b-(e*A-g*B)/z))}used=true}
    return{a,b,pw:above(a,b,0),pwIn:pw,po,ok,used,g:g0,draw:1-above(a,b,0)-above(b,a,0)+DRAW_BIAS}}

  const tick=o=>o<2?.01:o<3?.02:o<4?.05:o<6?.1:o<10?.2:o<20?.5:o<30?1:o<50?2:o<100?5:10; // Betfairin hinta-askeleet
  const price=(p,k)=>{const f=Math.min(1000,1/Math.max(p,1e-6));return Math.max(1.01,f-k*tick(f))};
  function bet(o){const S=o.mode==='liab'?o.S*(o.L-C)/(o.B*(o.L-1)):o.S,Ls=S*o.B/(o.L-C);return{S,B:o.B,L:o.L,Ls,liab:Ls*(o.L-1),win:S*(o.B-1),q:S*(o.B-1)-Ls*(o.L-1),top:S*(o.B-1)+Ls*(1-C)}}
  const net=n=>n>0?n*(1-C):n;                          // komissio vain markkinan nettovoitosta
  const lock=(b,O)=>b.win+net(b.Ls*(1-b.L/O));

  // Ottelun todennäköisyydet: P(voitto | johto d, minuutti m), laukeamisminuutit ja siirtymät
  function world(g,k){
    const W=[],M=[],fill=(A,m,t)=>{const r=1-F(t);A[m]={};for(let d=-3;d<=6;d++){const p=above(g.a*r*MA,g.b*r*MB,-d);A[m][d]={p,O:price(p,k)}}};for(let m=0;m<=END;m++){fill(W,m,m);fill(M,m,m-.5)} // W: minuutin lopussa, M: minuutin puolivälissä (maalihetki)
    const tr=(a,b)=>{const A=[pois(a,0),pois(a,1)],B=[pois(b,0),pois(b,1)];A[2]=1-A[0]-A[1];B[2]=1-B[0]-B[1];const t=[0,0,0,0,0];for(let u=0;u<3;u++)for(let v=0;v<3;v++)t[u-v+2]+=A[u]*B[v];return t};
    const pre=[],post=[],half=[];for(let m=1;m<=END;m++){const f=F(m)-F(m-1);pre[m]=tr(g.a*f,g.b*f);post[m]=tr(g.a*f*MA,g.b*f*MB);half[m]=tr(g.a*f*MA/2,g.b*f*MB/2)}
    let s=new Float64Array(23);s[10]=1;const trig=[0];let up=0,fail=0;
    for(let m=1;m<=END;m++){const o=new Float64Array(27);for(let i=0;i<23;i++)if(s[i])for(let e=0;e<5;e++)o[Math.max(0,i+e-2)]+=s[i]*pre[m][e];let t=0;for(let i=12;i<27;i++){t+=o[i];o[i]=0}s=o.slice(0,23);trig[m]=t;up+=t;fail+=t*(1-M[m][2].p)}
    return{g,k,W,M,post,half,trig,up,fail}}
  // Kevyt versio kerrointaulukkoon
  function chance(g){let s=new Float64Array(23);s[10]=1;let up=0,fail=0;const n=48;for(let m=1;m<=n;m++){const a=g.a/n,b=g.b/n,o=new Float64Array(25);for(let i=0;i<23;i++)if(s[i]){o[i+1]+=s[i]*a*(1-b);if(i)o[i-1]+=s[i]*b*(1-a);o[i]+=s[i]*(1-a*(1-b)-b*(1-a))}const t=o[12];o[12]=0;s=o.slice(0,23);const r=1-(m-.5)/n;up+=t;fail+=t*(1-above(g.a*r*MA,g.b*r*MB,-2))}return{up,fail}}

  // KAV: 2 maalin johto kutistui yhteen 0,957 kertaa niin usein kuin malli olettaa (8 785 johtoa, 95 % väli 0,92–0,99). Erotus siirretään voittoihin.
  const KAV=.957;
  // Suunnitelma: {now: % suljetaan heti, to: 1|0|-1|null tavoite, by: minuutti jolloin suljetaan viimeistään|null, max: odota vain jos 2 maalin johto tulee tähän mennessä|null}
  // Tulos: lista [todennäköisyys, luokka, O1, O2] – luokat: 0 ei laukea, 1 suljettu heti, 2 tavoite tuli, 3 aikaraja, 4 joukkue voitti, 5 ei voittanut
  // Jos reilu kerroin on alle 1,01, cash outia ei voi tehdä: veto jää loppuun (luokka 4 tai 5, O1 = 0).
  const none=x=>x.p>1/1.01;
  function outcomes(w,P){
    const R=[[1-w.up,0,0,0]],sh=P.now/100;
    for(let m=1;m<=END;m++){const t=w.trig[m];if(t<1e-9)continue;const A=w.M[m][2],O1=none(A)?0:A.O;if(sh>=1||(P.max&&m>P.max)||(P.by&&m>=P.by)){if(O1)R.push([t,1,O1,O1]);else R.push([t*A.p,4,0,0],[t*(1-A.p),5,0,0]);continue}
      let s=new Float64Array(15);s[8]=1;const T=P.to,lim=P.by||END;                        // indeksi 6 = tasan
      for(let n=m;n<=lim;n++){const o=new Float64Array(19);for(let i=0;i<15;i++)if(s[i])for(let e=0;e<5;e++)o[Math.min(14,Math.max(0,i+e-2))]+=s[i]*(n===m?w.half:w.post)[n][e];
        s=o.slice(0,15);if(T!==null)for(let i=0;i<=6+T;i++)if(s[i]>0){if(n<END){const z=T===1?KAV:1;const x=w.M[n][Math.max(-3,i-6)],q=t*s[i]*z;if(none(x))R.push([q*x.p,4,O1,0],[q*(1-x.p),5,O1,0]);else R.push([q,2,O1,x.O]);if(z<1)R.push([t*s[i]*(1-z),4,O1,0])}else R.push([t*s[i],i>6?4:5,O1,0]);s[i]=0}}
      for(let i=0;i<15;i++)if(s[i]>1e-12){const d=i-6;if(P.by){const x=w.W[lim][Math.max(-3,Math.min(6,d))],q=t*s[i];if(none(x))R.push([q*x.p,4,O1,0],[q*(1-x.p),5,O1,0]);else R.push([q,3,O1,x.O])}else R.push([t*s[i],d>0?4:5,O1,0])}}
    return R}
  function value(b,P,r){if(r[1]===0)return b.q;const sh=r[1]===1?1:r[2]?P.now/100:0,n1=sh?sh*b.Ls*(1-b.L/r[2]):0;const n2=r[1]===1?0:(1-sh)*(r[1]===4?-b.Ls*(b.L-1):r[1]===5?b.Ls:b.Ls*(1-b.L/r[3]));return b.win+net(n1+n2)}
  function evaluate(b,w,P,R){R=R||outcomes(w,P);let ev=0,v2=0,mn=1e9,mx=-1e9;const cat=[0,1,2,3,4,5].map(()=>[0,0]),d=[];
    for(const r of R){const v=value(b,P,r);ev+=r[0]*v;v2+=r[0]*v*v;cat[r[1]][0]+=r[0];cat[r[1]][1]+=r[0]*v;d.push([v,r[0]]);if(r[0]>1e-7){mn=Math.min(mn,v);mx=Math.max(mx,v)}}
    const u=b.S*b.B*w.fail;return{R,d,ev,lo:ev-u*(1-FL),hi:ev+u*(FH-1),sd:Math.sqrt(Math.max(0,v2-ev*ev)),mn,mx,cat:cat.map(c=>({p:c[0],v:c[0]?c[1]/c[0]:0}))}}
  // Suurin lay-kerroin, jolla suunnitelman odotusarvo on nolla (ottelun todennäköisyydet pysyvät samoina); f = nousujen kerroin
  function maxLay(o,w,P,R,f=1){const at=L=>{const b=bet({...o,mode:'stake',S:1000,L});let ev=0;for(const r of R)ev+=r[0]*value(b,P,r);return ev+(f-1)*1000*o.B*w.fail};
    let lo=1.02,hi=o.B*1.6+1;for(let i=0;i<26;i++){const m=(lo+hi)/2;at(m)>0?lo=m:hi=m}return(lo+hi)/2}
  // Tilanne kesken ottelun
  function now(b,w,m,d,real){
    const g=w.g,r=t=>1-F(t),wp=(d,t)=>above(g.a*r(t)*MA,g.b*r(t)*MB,-d),T=d>=2?1:d-1;let s=new Float64Array(33);s[16+d]=1;const p=wp(d,m),O=price(p,w.k),n=Math.max(4,Math.ceil((END-m)*2)),dt=(END-m)/n;let c=0,cv=0;
    for(let k=0;k<n;k++){const t=m+k*dt,f=F(t+dt)-F(t),pa=g.a*f*MA,pb=g.b*f*MB,o=new Float64Array(33);for(let i=1;i<32;i++)if(s[i]){o[i+1]+=s[i]*pa;o[i-1]+=s[i]*pb;o[i]+=s[i]*(1-pa-pb)}const h=o[16+T];o[16+T]=0;s=o;if(h>0){c+=h;cv+=h*lock(b,price(wp(T,t+dt),w.k))}}
    let W=0,L=0;for(let i=0;i<33;i++)i>16?W+=s[i]:L+=s[i];if(d===2){W+=c*(1-KAV);c*=KAV;cv*=KAV}const ev1=cv+W*b.q+L*b.top,ev3=(1-p)*b.top+p*b.q,U=real||O;
    const need=e=>{const y=(e-b.win)/b.Ls;return y<0?b.L/(1-y):b.L/Math.max(.001,1-y/(1-C))};
    return{p,O,U,v:lock(b,U),T,pc:c,avg:c?cv/c:0,rest:c<1?(W*b.q+L*b.top)/(1-c):0,ev1,ev3,be:need(Math.max(ev1,ev3))}}
  // P(kahden maalin johto syntyy minuuttiin t mennessä) ja mitä johdolle sen jälkeen tapahtuu
  function reach(g,m,T){let s=new Float64Array(33),c=0;s[18]=1;const n=Math.max(4,END-m),dt=(END-m)/n;
    for(let k=0;k<n;k++){const t=m+k*dt,f=F(t+dt)-F(t),A=[pois(g.a*f*MA,0),pois(g.a*f*MA,1)],B=[pois(g.b*f*MB,0),pois(g.b*f*MB,1)];A[2]=1-A[0]-A[1];B[2]=1-B[0]-B[1];const o=new Float64Array(37);
      for(let i=0;i<33;i++)if(s[i])for(let u=0;u<3;u++)for(let v=0;v<3;v++)o[Math.max(0,i+u-v)]+=s[i]*A[u]*B[v];for(let i=0;i<=16+T;i++){c+=o[i];o[i]=0}s=o.slice(0,33)}
    return c*(T===1?KAV:1)}
  function early(w,t){let p=0,k=0,e=0,l=0;for(let m=1;m<=t;m++){const q=w.trig[m];if(q<1e-9)continue;p+=q;k+=q*reach(w.g,m-.5,1);e+=q*reach(w.g,m-.5,0);l+=q*(1-w.M[m][2].p)}return{p,kav:k/p,tas:e/p,lose:l/p}}
  const winP=(g,d,m)=>{const r=1-F(m);return above(g.a*r*MA,g.b*r*MB,-d)};
  return{early,setC:c=>{C=c},END,MA,MB,FL,FH,BTTS_BIAS,fit,chance,above,over,btts,F,clock,tick,price,bet,lock,world,outcomes,value,evaluate,maxLay,now,winP}})();
if(typeof module!=='undefined')module.exports=EP;
