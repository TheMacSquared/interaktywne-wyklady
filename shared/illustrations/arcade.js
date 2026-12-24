// Sceny z boku w układzie 400 × 160. Każdy znak mapy to pojedynczy piksel.
function arcade({scene,moods,g,p,rect:r,rep,dot,type}) {
  const k='#191834',i='#333361',v='#665797',a='#ab7eac',w='#fff8d5',y='#ffce55',s='#ff9459',f='#d64a50',t='#2b9688',m='#79e4b7',b='#43a6d9',c='#9ee5f4';
  const colors={k,i,v,a,w,y,s,f,t,m,b,c,h:'#883849',x:'#fed296'};
  const sprite=(map,overrides={})=>map.split('/').map((line,row)=>[...line.matchAll(/([^.])\1*/g)].map(z=>r(z.index,row,z[0].length,1,overrides[z[1]]||colors[z[1]])).join('')).join('');
  const head='....kkkkk.../...kttmmmk../..kttttttkk./..kffyyyyyyk/..khhxxxxk../..khxxkxkxk./...kxxxxxxk./....kkkkkk..';
  function hero(n,step=0,headOnly=false){
    const feet=['...kii..ik../..kii...vkk./..kkk...kkk.', '...kivvik.../....kiik..../....kkkkk...','...kii..ik../..kvk...ikk./.kkkk...kkk.'][step];
    const hats=['....kkkkk.../...kttmmmk../..kttttttkk./..kffyyyyyyk','...kkkkkk.../..khhssshk../.khhhhhhhhk./.khhhhxhxxk.','....kkkkk.../...kyyyywk../..kyyyyyyyk./.kyyyyyyyyyk'];
    const face=hats[n]+'/'+head.split('/').slice(4).join('/');
    if(headOnly)return sprite(face);
    return sprite(face+'/..kkftyykk../.kffktmmttk./.kffktttkxk./.khhktttkxk./.kkkxhhkkk../...kkkkkk.../'+feet,{t:[t,f,b][n],m:[m,s,c][n]});
  }
  const actor=(x,y,n=0,flip=false,scale=1)=>g(x,y,flip?-scale:scale,g(-6,-16,1,hero(n)));
  const sky=(night=false)=>rep(16,j=>r(0,j*10,400,10,(night?[k,'#21204a',i,'#504587',v,a,f,s]:['#365ab1','#3d76c4','#408cd3',b,'#60c2e0','#79d9e8',c,w])[j>>1]))+
    (night?rep(53,j=>r(j*97%398,j*j*31%80,1,1,w))+dot(333,30,15,w)+dot(327,26,13,i):dot(317,34,21,w))+
    rep(6,j=>g(69*j-14,18+((j*37)%42),1,r(0,0,55,2,night?a:c)+r(4,-3,38,3,night?v:w)+r(12,-7,15,4,night?v:w)+r(15,-9,10,3,night?v:w)));
  const mountain=(x,h,col)=>g(x,115,1,p('M-100 0L-39-'+Math.floor(h*.72)+'L-28-'+Math.floor(h*.6)+'L0-'+h+'L80 0Z',col)+
    g(0,-h,1,p('M-19 25L0 0L21 23L6 15L4 23L-6 13Z',w)));
  const ridge=()=>rep(6,j=>mountain(j*79,46+j*17%43,j%2?'#648ac1':'#5470ab'))+
    rep(13,j=>dot(j*36,119,21+j*19%14,i));
  const town=()=>rep(25,j=>g(j*17,54+j*71%51,1,r(0,0,15,70,i)+r(1,1,10,60,v)+r(5,-3,6,3,i)+
    rep(12,z=>r(2+(z%3)*4,4+Math.floor(z/3)*8,2,4,(j+z)%4?a:y))))+
    rep(22,j=>dot(j*20,117,6+(j*17)%10,k));
  const ground=(ice=false)=>r(0,129,400,31,k)+rep(25,j=>g(j*16,129,1,r(0,0,16,2,ice?w:m)+r(0,2,16,4,ice?c:t)+r(0,6,15,7,ice?b:i)+r(3,5,7,4,ice?c:t)+r(2,13,5,2,v)+r(7,18,8,7,i)+r(8,18,5,2,v)+r(0,25,5,4,i)));
  const tree=(x,h)=>g(x,129,1,r(-3,-h,7,h,k)+r(-1,4-h,2,h-5,'#784361')+g(0,-h,1,rep(3,j=>g(0,-10*j,1,p('M-18 7L-3-15H3L18 7Z',k)+p('M-15 3L0-16L11 1H3L1 4Z',t)+p('M-12 0L0-16L-3-5Z',m)))));
  const lamp=x=>g(x,129,1,r(-2,-47,3,47,k)+r(-4,-7,7,7,v)+r(-6,-55,12,10,k)+r(-4,-53,8,6,y)+r(-2,-53,4,5,w)+r(-8,-56,16,2,k)+r(-4,-58,8,2,k));
  const ledge=(x,y,n)=>g(x,y,1,rep(n,j=>r(j*12,0,12,10,k)+r(j*12,0,12,2,y)+r(j*12+1,2,10,5,'#a54447')+r(j*12+1,2,9,2,s)));
  const rotor=(x,y,n)=>g(x,y,n,r(-14,-14,29,29,k)+r(-13,-13,27,26,v)+r(-12,-12,25,24,'#958dbb')+dot(0,0,11,k)+
    rep(4,j=>g(0,0,1,r(-3,-9,6,5,b)+r(-2,-8,5,6,c)+r(-1,-6,3,5,w)+r(-12,-12,2,2,k),90*j))+dot(0,0,3,i)+dot(0,0,2,y));

  function stop(){
    const bus=g(98,81,1,r(0,4,127,37,k)+r(3,2,118,4,k)+r(18,0,32,3,i)+r(1,6,122,31,y)+r(1,23,125,10,f)+r(3,8,120,14,k)+
      rep(3,j=>g(4+36*j,9,1,r(0,0,22,12,b)+r(1,1,19,3,c)+r(11,0,1,12,k)+
        rep(2,q=>r(3+q*12,6,4,5,i)+r(3+q*12,5,4,3,s)+r(2+q*12,4,5,2,k))+
        (j<2?r(23,-1,12,32,k)+r(24,1,10,24,b)+r(28,1,2,25,k)+r(24,27,10,1,y):'')+
        dot(11,32,7,k)+dot(11,32,4,v)+dot(11,32,2,w)))+
      r(100,7,24,18,k)+r(102,13,19,10,b)+r(102,14,9,4,c)+r(118,27,8,3,w)+
      g(110,7,1,sprite('yyy/y.y/yyy/y.y/y.y')));
    return sky()+town()+ground()+bus+lamp(72)+tree(22,39)+tree(386,55)+
      r(251,91,2,38,k)+r(243,82,17,14,k)+r(244,83,15,12,b)+type(251,93,'A',11,w)+
      r(271,97,54,30,i)+r(273,98,50,21,c)+r(296,97,2,23,i)+r(268,94,60,5,k)+r(269,94,58,3,f)+r(295,119,25,3,y)+r(270,122,56,7,i)+
      actor(283,129,0,true,1.25)+lamp(352);
  }
  function cast(){
    return sky()+ridge()+ground()+tree(15,31)+tree(378,52)+tree(354,27)+
      ledge(52,97,5)+ledge(146,70,6)+ledge(257,99,5)+
      actor(83,97,1)+actor(185,70,2,true)+lamp(322)+
      rep(4,j=>g(229+j*13,74-Math.round(Math.sin(j)*13),1,r(0,0,6,8,k)+r(1,-1,4,8,y)+r(2,0,1,5,w)))+
      '<g data-walk="1" shape-rendering="crispEdges">'+g(112,113,1,rep(3,j=>'<g class="step step'+j+'">'+hero(0,j)+'</g>'))+'</g>';
  }
  function portraits(){
    return sky(true)+ridge()+ground()+rep(3,j=>{
      const face=moods[j],xx=86+114*j;
      const mouth=face==='smile'?'...k...k.../....kkk....':face==='speaking'?'....kkk..../....khk..../....kkk....':'....kkk..../...k...k...';
      const faceMap=['...kkkkkkk.../..ktttmmmtk../.ktttttttttk./kffyyyyyyyyyk','...kkkkkk..../..khhssshkk../.khhhhhhhhhh./khhhhxhxxhhhk','....kkkkk..../..kkyyyyykk../.kyyyyyyywyk./kyyyyyyyyyyyk'][j];
      return g(xx-42,14,1,r(0,0,84,86,k)+r(2,2,80,82,w)+r(4,4,76,78,i)+r(7,7,70,72,[t,v,b][j])+
        g(16,12,4,sprite(faceMap+'/khxxxxxxxxxhk/khxxxxxxxxxhk/khxxxxxxxxxhk/khxkkxxxkkxhk/.kxkkxxxkkxk./.kxxxxxxxxxk./.ksxxxxxxxsk./.kxxxxxxxxxk./..kxxxxxxxk../...kkkkkkk.../..kttmmmttk../.ktttttttttk.')+g(1,10,1,sprite(mouth))+(face==='worried'?r(3,6,2,1,k)+r(8,6,2,1,k):'')))+actor(xx,129,j,j===2);
    });
  }
  function pad(){
    return sky(true)+ridge()+ground()+rep(3,j=>r(15+j*130,102,56,27,i)+r(18+j*130,105,49,22,v)+r(18+j*130,113,49,3,y))+
      g(177,14,1,r(-24,100,115,12,k)+r(-16,112,12,3,i)+r(72,112,12,3,i)+r(0,10,22,91,v)+
      rep(6,j=>g(0,10+j*15,1,r(-2,0,26,2,k)+p('M0 0H4L22 15H18ZM22 0H18L0 15H4Z',s)))+r(-3,7,4,94,f)+r(21,7,4,94,f)+r(3,0,13,10,k)+r(9,-7,2,8,y)+
      rep(3,j=>r(23,23+j*25,33,4,f))+r(48,50,22,50,w)+r(52,28,14,24,w)+p('M48 51L52 45H66L70 51ZM52 29L59 13L66 29Z',w)+r(58,4,2,19,f)+r(63,28,3,24,c)+r(65,49,5,51,c)+r(48,54,22,4,k)+r(48,79,22,4,k)+r(51,85,4,15,k)+r(61,85,4,15,k))+
      lamp(88)+actor(111,129,2)+actor(319,129,1,true)+r(8,8,50,15,k)+type(33,19,'LC-34',10,w);
  }
  function blaze(){
    const flame=(x,y,z)=>g(x,y,z,sprite('....f..../...ff..../...fsf.../.f.fsff../.ffsyfsf./.fsysyff./ffswyysff/fsywyysff/fswwwyyff/ffsyysff.'));
    return sky(true)+town()+ground()+rep(15,j=>dot(77+j*10,27+j%3*11,25,i))+
      rep(9,j=>flame(66+j*17,23+j%3*6,4))+r(52,72,184,57,'#97475d')+p('M41 74L144 44L245 74Z',k)+r(47,73,194,5,f)+
      rep(3,j=>g(62+j*58,82,1,r(0,0,46,47,k)+r(1,0,44,9,v)+flame(4,11,3.6)+flame(25,27,2)))+
      actor(269,129,2,true)+actor(322,129,1)+lamp(371)+r(243,51,144,36,k)+r(245,53,140,32,w)+p('M260 84L268 96L275 84Z',w)+type(315,66,'Pożar!',12,f)+type(315,79,'Wszyscy na zewnątrz!',10,k);
  }
  function ice(){
    const bird=(x,z,j)=>g(x,117-z*15,z,sprite('....kkkk.../...kiiiik../..kiiiiwkk./..kiiikikyy/..kiiiwwk../..kiiiwwwk./.kiiiwwwwk./.kiikwwwwk./kiikkwwwwk./kkikkwwwwk./..kkkwwwwk./..kkkwwwk../...kkwwkk../...kkkkkk../..yy..yyy..',{y:j===2?y:i})+
      (j===1?r(4,2,2,1,w)+r(5,4,2,1,w):j===2?r(3,1,3,1,w):'')+r(2,14,3,1,y)+r(6,14,3,1,y));
    return sky()+ridge()+r(0,107,400,53,b)+rep(30,j=>r((j*83)%400,109+j*11%51,12,1,c))+
      rep(3,j=>g(j*147-14,119,1,r(0,0,117,10,c)+r(4,-3,111,5,w)+r(12,9,83,4,v)+r(20,6,12,10,c)))+
      bird(40,1.6,0)+bird(184,2,1)+bird(331,2.4,2);
  }
  function fans(){
    return bgFactory()+ground()+r(37,34,13,94,i)+r(40,34,3,92,v)+r(36,47,81,13,k)+r(36,49,80,6,t)+
      rotor(144,70,3)+ledge(94,112,9)+actor(233,129,2,true)+r(270,27,110,66,k)+r(273,30,104,60,i)+rotor(324,59,1.4)+r(324,90,4,39,k);
  }
  function bgFactory(){return r(0,0,400,160,k)+rep(8,j=>r(j*53,0,50,129,i)+r(j*53,0,2,129,v)+r(j*53+7,8,36,4,m)+r(j*53+9,9,32,2,w))}
  if(scene==='kit')return {actor,sky,town,ground,ridge,tree,lamp,hero,rotor};
  return '<g transform="scale(2)" shape-rendering="crispEdges">'+({body:cast,face:portraits,pad,bus:stop,warehouse:blaze,ice,fan:fans})[scene]()+'</g>';
}
