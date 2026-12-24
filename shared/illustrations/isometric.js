// Widok 2:1. Boczne ściany mają lokalne współrzędne, żeby można było
// rysować na nich okna, drzwi i maszyny w płaszczyźnie właściwej ściany.
function isometric({scene,moods,g,p,rect:r,rep,dot,type,l,o,bg,tint,uid}){
  const k='#151a1d', iron='#394247',rust='#94452e',copper='#d18142',ochre='#d8a85e',
    lamp='#ffe9a1',ash='#a3987b',teal='#4a807d',glow='#88efc0',bone='#eee2bd';
  const gradients=[['#ffb742','#da5712'],['#80f4d0','#089ca6'],['#443725','#00040b']];
  const defs='<defs>'+gradients.map(([a,b],j)=>'<radialGradient id="'+uid+'g'+j+'"><stop stop-color="'+a+'" stop-opacity="'+(j===2?0:.83)+'"/><stop offset="1" stop-color="'+b+'" stop-opacity="'+(j===2?.56:0)+'"/></radialGradient>').join('')+'</defs>';
  const spot=(x,y,w,h,j=0)=>o(x,y,w,h,'url(#'+uid+'g'+j+')');
  const skew=(x,y,dir,body)=>'<g transform="matrix(1 '+(.5*dir)+' 0 1 '+x+' '+y+')">'+body+'</g>';
  const top=(x,y,w,d,color)=>p('M'+x+' '+y+'l'+w+' '+w/2+' -'+d+' '+d/2+' -'+w+' -'+w/2+'Z',color);
  function block(x,y,w,d,h,roof,left,right,front='',side=''){
    return skew(x-d,y-h+d/2,1,r(0,0,w,h,left)+front)+skew(x+w-d,y-h+(w+d)/2,-1,r(0,0,d,h,right)+side)+top(x,y-h,w,d,roof);
  }
  const floor=(ice=false)=>bg(ice?'#254760':'#29292a')+
    rep(19,j=>rep(14,i=>{
      const x=i*68-38+j%2*34,y=j*17-15;
      return top(x,y,33,33,(ice?['#78a5b5','#7ea8bc','#8aafbe']:['#615849','#544f45','#514f49'])[(i*79+j*j)%3])+
        l('M'+(x-30)+' '+(y+17)+'l30-15',ice?'#c3dbe0':'#80735b',1);
    }))+rep(160,j=>r(j*173%800,j*j*61%321,1+j%6,1,k));
  const crate=(x,y,size=1)=>g(x,y,size,block(0,0,34,32,31,'#af8253','#86532e','#4f351f',
    l('M2 2H32V29H2ZM2 2L32 29M32 2L2 29','#432e24',3),l('M4 0V30M27 0V30',k,4))+l('M-25-18l29 14m-12-23l32 15',iron,4));
  function torch(x,y){
    return g(x,y,1,spot(0,0,100,45)+o(0,0,13,6,k)+r(-4,-75,8,75,k)+r(-2,-71,2,68,copper)+r(-11,-98,22,28,k)+r(-8,-94,16,19,ochre)+spot(0,-86,68,71)+r(-5,-93,10,16,lamp)+r(-2,-93,4,16,'#fffada')+p('M-15-97L0-108L15-97Z',iron));
  }
  const wall=(x,y,dir,count)=>skew(x,y,dir,rep(count,j=>g(53*j,0,1,r(0,-121,52,121,iron)+r(1,-115,49,102,'#504c43')+
    rep(5,q=>r(3,-110+q*19,46,2,'#322f2c'))+r(0,-121,53,6,ash)+r(0,-117,4,117,k)+
    (j%3===1?r(9,-92,34,40,k)+r(13,-88,26,30,'#a96235')+r(23,-88,4,32,k)+r(12,-75,30,4,k)+spot(25,-74,49,54):''))));
  function person(x,y,q,j){
    const cloth=[teal,rust,'#7c7356'][j],edge=[glow,'#f8aa58',bone][j];
    const cloak=[ 'M-12-70Q-24-64-30-13L-12-16L13-30L20-53Z',
      'M-19-64L-18-29L20-31L13-68Z','M-16-67L-23-6L-3-15L20-9L14-68Z'][j];
    return g(x,y,q,o(-7,-1,33,9,'#171613aa')+
      p('M-11-40L-18-5L-9-2L-3-25L9-6L18-10L10-44Z',k)+p('M-17-10L-8-7L-3 3H-21ZM9-10L16-13L26-5L15 0Z','#271c1a')+
      p(cloak,cloth)+
      l('M-14-20L-18-6L-11-3M11-19L17-11L21-8',ash,1.3)+p('M-16-65L-24-17L-8-34L-4-58L5-35L13-44L12-65Z',iron)+
      p('M-16-36L-7-28L-4-10L-12-17ZM4-36L12-39L17-21Z','#242f36')+
      l('M-14-61L-3-51L14-64M-17-38L13-42',ochre,4)+
      p('M-21-66L-7-74L-1-60L-22-52Z',ash)+l('M-20-64L-7-72',edge,3)+
      l('M-16-51L-10-37L7-45',k,10)+l('M-16-51L-10-37L7-45',cloth,6)+dot(8,-45,4,'#e1a675')+
      (j===0?l('M8-7L19-86',k,4)+dot(19,-86,5,glow)+spot(19,-86,25,26,1):
       j===1?l('M-21-20L22-61',ash,4)+l('M-9-41L4-29',ochre,5):o(13,-39,12,17,rust)+o(13,-41,8,13,ochre)+dot(13,-41,4,k))+
      p('M-8-79L3-88L13-80L12-67L6-61L-7-70Z','#c08a5d')+
      p('M-13-69L-12-85L-3-94L11-90L17-80L0-80L-3-62Z',j===1?k:cloth)+
      l('M-5-80L-5-70L-1-66M8-68L12-70',ochre,1.5)+l('M-12-82L-5-92L9-89',edge,2)+l('M5-75L12-76',k,3)+dot(10,-75,1.3,lamp));
  }
  function party(){
    return floor()+wall(-24,92,-1,8)+wall(482,-24,1,8)+
      block(386,105,117,108,11,iron,k,k)+top(386,93,112,104,'#736146')+
      spot(407,158,248,115)+torch(141,155)+crate(688,153)+crate(630,188)+crate(665,187)+
      g(394,173,1,top(0,-29,33,33,teal)+top(0,-26,30,30,iron))+
      person(395,174,1.34,0)+person(267,225,1.18,1)+person(516,245,-1.23,2)+
      crate(74,238,1.4)+torch(677,306)+rep(6,j=>top(226+j*32,265-j*8,6,6,glow));
  }
  function portrait(j){
    return p('M-64-19L-50-85L6-108L56-59L60-13L37 42L7 67L-43 33Z','#ae744e')+
      p('M8-74L52-50L50-10L63 3L44 9L40 37L9 52L-5 23L13 3L-2-26Z','#efb573')+
      l('M-54-12L-48 18L-30 38M52-12L54 8L44 14',ochre,2)+p('M-40-18L-9-19L-14-9L-35-9ZM15-17L48-25L43-11L21-9ZM-3-6L15 7L-10 5Z',k)+
      dot(-21,-14,3,glow)+dot(31,-16,3,glow)+
      l(moods[j]==='worried'?'M-42-23L-6-35M15-38L47-29':'M-44-28Q-30-34-8-29M16-30Q35-36 47-31',k,5)+
      (moods[j]==='speaking'?o(8,25,12,9,k)+l('M1 21L15 20',bone,3):l(moods[j]==='smile'?'M-13 18Q6 35 29 15':moods[j]==='worried'?'M-12 30L8 20L25 25':'M-9 24H23',k,5))+
      [p('M-92 82L-82-44L-34-112L16-126L82-56L80 60L59 21L42-47L1-75L-44-43L-36 37Z',teal)+l('M-75 26L-53-48L2-82L48-50L67 14',glow,4),
      p('M-65 12L-70-65L-42-100L-21-98L5-122L60-90L75-43L31-68L-12-48L-3-74L-43-48Z',k)+l('M-43-69L1-105L43-83',rust,8)+l('M26-42L38 8',rust,2),
      p('M-72 26L-72-73L-16-114L44-95L73-52L6-37L-45-49L-43 49Z',ash)+l('M-70-54L8-39L71-54M9-98L8-41',ochre,7)+p('M-47 15L-15 44L36 42L10 93L-23 72Z','#564233')][j];
  }
  function portraits(){
    return bg('#262420')+rep(3,j=>g(143+j*257,158,1,
      r(-116,-144,232,288,k)+r(-111,-139,222,278,ash)+r(-108,-136,216,272,iron)+r(-101,-129,202,258,k)+
      spot(11,-23,128,165,j===0?1:0)+
      p('M-99 128V89L-54 57L-26 48H21L74 64L100 99V128Z',[teal,rust,'#817052'][j])+
      p('M-94 121L-75 79L-38 62L-14 120ZM24 120L48 67L90 91L98 121Z',iron)+
      l('M-89 95L-51 64L-18 83M32 79L51 64L85 86',ochre,5)+
      portrait(j)+
      rep(4,q=>dot(q%2?104:-104,q<2?-132:132,4,ochre))));
  }
  function transit(){
    const windows=rep(6,j=>r(7+j*35,9,30,34,k)+r(9+j*35,11,26,24,teal)+r(10+j*35,11,17,5,glow));
    const bus=block(291,62,220,85,87,ash,'#ac5934','#8d3926',windows+
      r(1,48,218,7,ochre)+rep(2,j=>r(59+j*83,6,30,81,k)+r(62+j*83,10,24,46,iron)+r(73+j*83,9,3,70,k))+
      rep(3,j=>dot(31+j*80,85,16,k)+dot(31+j*80,85,8,ash)+dot(31+j*80,85,4,iron)),
      r(4,4,77,51,k)+r(7,20,71,29,teal)+r(9,22,28,5,glow)+r(39,20,4,29,k)+type(42,17,'A',15,lamp)+
      r(3,78,79,9,k)+dot(11,68,6,lamp)+dot(73,68,6,lamp));
    return floor()+wall(521,-3,1,7)+p('M0 0H188L800 306V320H425L0 107Z',iron)+
      rep(7,j=>skew(j*116,52+j*58,1,r(0,0,51,4,ash)))+
      torch(144,115)+g(0,39,1,bus+top(292,-18,90,35,'#655f53')+top(404,40,44,31,iron))+
      spot(536,251,96,60)+r(571,94,5,102,k)+dot(573,92,19,ochre)+type(573,100,'A',23,k)+
      person(625,218,-.74,0)+torch(726,263)+crate(107,208);
  }
  function pad(){
    return floor()+wall(624,0,1,5)+spot(362,191,280,142,1)+
      block(382,77,159,168,18,iron,k,k)+top(382,63,148,160,'#656251')+
      rep(5,j=>g(300,43+j*31,1,block(0,0,27,22,32,rust,iron,k,l('M0 0L27 32M0 32L27 0',copper,3),l('M0 0L22 32M0 32L22 0',rust,3))))+
      rep(3,j=>skew(304,44+j*49,1,r(0,0,107,9,rust)+r(0,0,109,2,ochre)))+
      g(412,211,1,o(0,0,41,17,k)+r(-24,-114,48,113,bone)+r(5,-114,19,113,ash)+o(0,-115,24,11,bone)+
        r(-15,-155,30,42,bone)+r(5,-155,10,42,ash)+p('M-15-155L0-186L15-155Z',bone)+r(-2,-194,4,22,rust)+
        rep(2,j=>r(-24,-94+j*47,48,7,k))+rep(3,j=>r(-21+j*16,-34,6,34,k)))+
      crate(169,228)+torch(120,196)+person(517,262,-.74,2)+torch(638,228)+type(100,50,'LC-34',27,lamp);
  }
  const flame=(x,y,q)=>g(x,y,q,spot(0,-40,112,105)+p('M-36 0L-34-73L-17-46L-3-120L20-62L34-90L35 0Z','#f76123')+p('M-24 0L0-69L9-22L21-44L24 0Z',lamp));
  function warehouse(){
    return floor()+spot(258,182,373,174)+
      rep(6,j=>flame(111+63*j,109,.62+j%3*.14))+
      block(230,91,262,145,86,'#5e3b2f','#71392a','#4c362c',
        rep(3,j=>r(9+j*87,12,69,84,k)+flame(44+j*87,84,.73)),rep(4,j=>r(8+j*35,14,24,33,ochre)))+
      flame(225,108,.78)+flame(295,129,.93)+crate(523,161)+crate(566,191)+
      person(467,302,-1,2)+person(616,242,-.86,1)+torch(693,303)+
      rep(30,j=>dot(115+(j*57)%249,11+(j*37)%95,1+j%2,lamp))+r(520,25,232,52,k,4)+type(636,59,'Pożar!',26,lamp);
  }
  function ice(){
    return bg('#223947')+rep(60,j=>top(j*91%815,j*j*31%315,37,5,j%2?'#38565f':'#48747b'))+
      block(358,28,313,221,24,'#c8d6c6','#80b5bd','#508b95')+
      block(386,33,99,63,30,bone,'#99bfc3','#618c97')+block(80,98,63,72,17,bone,ash,teal)+
      rep(3,j=>g([288,427,525][j],[175,221,162][j],[.89,-1.1,.94][j],o(-14,0,37,10,'#4e7684')+
        o(0,-39,23,42,k)+dot(1,-84,18,k)+o(10,-40,15,34,bone)+p('M-7-64L-39-21L-15-35Z',iron)+
        p('M16-90L39-82L16-79ZM-12-5L23-8L28 2H-19Z',ochre)+dot(8,-90,3,lamp)))+
      rep(56,j=>dot(j*133%798,j*j*83%320,1.7,bone));
  }
  function fan(){
    const vent=dot(0,0,65,k)+dot(0,0,58,iron)+rep(3,j=>g(0,0,1,p('M-4 0Q-48-60 12-51Q32-37 5-4Z',ash),j*120))+dot(0,0,12,copper);
    return floor()+wall(360,83,-1,10)+
      block(213,150,182,88,143,ash,teal,iron,g(91,74,.91,vent+rep(12,j=>l('M-56 '+(j*10-54)+'h112',k,2))),rep(5,j=>r(10,20+j*19,68,10,k)))+
      person(418,293,-1.06,2)+torch(477,244)+r(535,51,199,208,k,7)+r(541,57,187,196,teal,5)+r(546,62,177,186,k)+g(635,154,1.13,vent);
  }
  if(scene==='kit')return {portrait,defs,person,top,block,crate,torch,wall,spot,floor,skew};
  return defs+({face:portraits,body:party,bus:transit,pad,warehouse,ice,fan})[scene]()+spot(400,165,558,321,2);
}
