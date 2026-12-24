// Osobna siatka 320 × 128. Postacie z mapy i większe portrety dialogowe.
function jrpg({scene,embedded,moods,g,p,rect:r,rep,dot,type,l,o}){
  const k='#191738',n='#28225c',v='#56417f',purple='#936db0',rose='#cb4e76',orange='#ef7951',
    y='#ffc55b',cream='#fff0ad',w='#fff9e2',turq='#42b398',light='#9ee089',green='#4e995c',
    pine='#295467',sea='#4177be',sky='#81e2eb',skin='#ffca94',shadow='#d47a68';
  const hair=[[pine,turq,sky],['#853452',orange,y],[v,purple,'#f1b3dd']];
  const coats=[[v,rose],[n,sea],[pine,turq]];
  const tile=(map,palette)=>map.split('/').map((line,row)=>[...line.matchAll(/([^.])\1*/g)].map(z=>r(z.index,row,z[0].length,1,palette[z[1]])).join('')).join('');
  const cuts=[
    '......kk...k....../....kkbhkkkhkk..../..kkbhhhbbhhhbk.../.kbhhllhhhhbbhhk../.khllhhhhhhhhhlhk./kbhhhhhhhhbhhbhbk.',
    '.......k....kk..../....k.kbkkkbhk..../..kkbkhhhbhhhkkk../.kbhhhllhhhhhhk.../kkbhhllhhbhhhlhkk./.kbhhhhhhhhhhhbk..',
    '......kkkkk......./....kkbhllhkk...../...kbhllhhhhbhk..../..kbhlhhhhhhhhbk../.kbhhhhhbhhhlhhk../.kbhhhhbbhhhhbhk..'
  ];
  function sprite(j){
    const map=cuts[j]+'/kbhhhbbhbsbhhbbhk./.kbhsbhbssshbshbk./.kbhskxssxxskshbk./.kbbskxxxxxskxbbk./.kbbsnxxxxxxnxbkk./.kbbssxxxxxxxsbk../..kbkssxxxxsskbk../...kkkyyyyyykkk.../...kddcywwycddk.../..kcckcyyycckcck../..kddkccyycckddk../..kxxkccddcckxxk../..ksskddddddkssk../...kkcyyyyyyckk.../....kdccddccdk..../...kdddk..kdddk.../...kyyyk..kyyyk.../...kkkkk..kkkkk...';
    const [b,h,glint]=hair[j];
    return o(0,-1,10,3,'#21204c77')+g(-9,-24,1,tile(map,{k,n,b,h,l:glint,s:shadow,x:skin,d:coats[j][0],c:coats[j][1],w,y}));
  }
  function frame(x,y0,width,height){
    return r(x,y0,width,height,k)+r(x+1,y0+1,width-2,height-2,w)+r(x+2,y0+2,width-4,height-4,purple)+r(x+3,y0+3,width-6,height-6,n)+
      rep(2,q=>r(x+4,y0+4+q*(height-11),width-8,3,v));
  }
  function portraits(){
    return r(0,0,320,128,k)+rep(3,j=>g(6+j*104,5,1,frame(0,0,99,118)+g(49,56,j===2?-1:1,portrait(j,moods[j]))));
  }
  function portrait(j,m){
    const [b,h,glint]=hair[j];
    return p('M-42 45L-35-23L-14-41L20-36L34-18L39 49Z',b)+
      p('M-43 54L-38 34L-10 21L11 20L40 35L44 54Z',coats[j][1])+
      p('M-42 54L-35 33L-19 31L3 54ZM13 54L27 32L39 35L43 54Z',coats[j][0])+
      p('M-10 18H13L15 34L4 44L-8 36Z',shadow)+
      p('M-24-15L-7-32L23-29L30-10L26 13L9 29L-14 17L-23 4Z',skin)+
      p('M-20 1L-14 16L8 28L-7 12L-16-3Z',shadow)+
      rep(2,d=>g(-9+28*d,0,d?-1:1,
        p('M-9-5L7-3L6 5L-4 7Z',w)+r(-3,-4,7,10,k)+r(-2,1,5,4,h)+r(-1,-3,3,3,w)+
        p('M-11-8L-5-5H7V-2H-7Z',k)+l(m==='worried'?'M-8-10L5-15':'M-8-12Q-2-14 5-12',b,2)))+
      r(8,8,2,2,shadow)+(m==='smile'?p('M1 14H15L9 20Z',rose):m==='speaking'?o(8,17,4,5,rose):l(m==='worried'?'M2 19L6 16L13 18':'M3 17H12',rose,1.5))+
      p(['M-41-3L-32-37L-17-45L-1-40L14-49L35-34L42-14L21-21L26-13L9-19L-2-8L-1-22L-22 6L-19-12L-36 17Z',
      'M-42-10L-35-31L-41-39L-14-36L-19-49L5-40L22-51L21-42L43-36L30-31L41-16L20-24L12-10L8-32L-25 0L-23-15L-34 13Z',
      'M-40 17L-37-29L-14-46L10-47L29-34L40-1L22-24L13-15L0-28L-14-11L-21-19L-20 17L-27 4L-32 31Z'][j],h)+
      p('M-35-16L-25-32L-8-36L-17-30L4-35L-18-22L-13-30Z',glint)+p('M-23 25L4 45L26 26L11 49H-1Z',y)+dot(5,47,5,k)+dot(5,46,3,glint)+r(-25,7,4,8,y);
  }
  function terrain(){
    return r(0,0,320,128,green)+rep(115,j=>g((j*79)%323,(j*j*17)%131,1,
      p('M0 4L-2 0L2 2L5-2L3 4Z',j%3?light:pine)+(j%7?'':r(-2,1,3,2,y))))+
      p('M0 68L76 65L113 72L147 60L169 0H212L190 58L240 68L320 56V89L250 99L170 88L113 103L0 97Z','#cc9762')+
      p('M0 71L76 68L113 75L150 62L172 0H209L187 60L240 71L320 59V86L250 96L170 85L113 100L0 94Z','#ebc880')+
      rep(38,j=>r(j*83%320,76+j*19%14,2+j%3,1,j%2?'#b78356':cream));
  }
  function tree(x,y0,q=1){
    return g(x,y0,q,o(0,-3,19,6,pine)+r(-4,-23,8,22,k)+r(-3,-17,4,15,'#89504d')+
      rep(3,j=>g(0,-j*11,1,p('M-22-9L-17-21L-9-26L-6-33L7-33L16-22L22-12L10-6H-11Z',pine)+
        p('M-19-12L-12-26L-3-34L10-30L18-15L10-19L5-12L1-16L-6-11L-9-17Z',turq)+p('M-14-19L-9-30L-1-35L8-31L-1-28L-5-21L-8-25Z',light))));
  }
  const forest=(yy)=>rep(10,j=>tree(j*35+1,yy+7*(j%3),.87+(j%4)/10));
  const party=(x,y0)=>spriteAt(x-25,y0-7,1)+spriteAt(x+25,y0-7,2)+spriteAt(x,y0,0);
  function spriteAt(x,y0,j,q=1){return g(x,y0,q,sprite(j))}
  const sign=(x,y0)=>r(x-2,y0-27,4,27,k)+r(x-11,y0-25,22,12,k)+r(x-10,y0-24,20,9,'#b86e42')+type(x,y0-16,'➜',10,w);
  function map(){
    return terrain()+forest(31)+tree(21,62)+tree(298,59)+sign(227,63)+
      spriteAt(98,88,1,1.55)+spriteAt(145,91,0,1.55)+spriteAt(190,85,2,1.55)+
      tree(25,145,1.2)+tree(56,158)+tree(285,147,1.2)+tree(316,139)+
      frame(88,101,158,24)+rep(3,j=>g(95+j*50,108,1,r(0,0,42,4,k)+r(1,1,39,2,light)+r(0,6,42,4,k)+r(1,7,25+5*j,2,sky)));
  }
  function house(x,y0){
    return g(x,y0,1,r(-43,-32,86,32,'#834654')+r(-40,-31,80,27,cream)+
      r(-9,-26,18,26,k)+r(-7,-23,14,23,'#934b47')+r(2,-13,3,3,y)+
      rep(2,j=>r(-34+j*51,-21,17,13,n)+r(-32+j*51,-19,13,9,y)+r(-26+j*51,-20,2,11,'#aa6345'))+
      r(21,-65,8,24,n)+r(23,-64,4,20,orange)+rep(6,j=>r(-47+2*j,-33-5*j,94-4*j,6,n)+r(-46+2*j,-33-5*j,92-4*j,4,j%2?rose:orange)));
  }
  function transit(){
    return terrain()+forest(29)+house(57,65)+house(271,64)+
      r(0,69,320,42,v)+r(0,70,320,2,purple)+rep(13,j=>r(j*26,102,12,2,w))+
      g(37,48,1,r(2,0,113,6,k)+r(0,4,119,43,k)+r(1,5,116,38,y)+r(1,8,116,4,cream)+r(1,31,116,8,rose)+
      rep(3,j=>g(4+33*j,12,1,r(0,0,19,15,n)+r(2,1,15,12,sea)+p('M2 2H15L3 10Z',sky)+dot(10,33,7,k)+dot(10,33,4,purple)+dot(10,33,2,w)+
        (j===2?'':r(21,-2,10,35,k)+r(22,0,8,26,sea)+r(25,0,2,26,n))))+
      r(91,5,26,23,k)+r(94,15,21,11,sky)+type(104,14,'A',9,y)+r(110,33,7,4,w))+
      r(178,37,3,30,n)+frame(170,23,19,18)+type(179,36,'A',11,w)+party(217,85)+tree(11,136)+tree(311,145);
  }
  function base(){
    return r(0,0,320,128,n)+rep(8,j=>rep(20,q=>r(16*q,16*j,15,15,j%2?v:'#50477a')))+
      rep(2,j=>g(13+265*j,0,1,r(0,0,28,128,k)+r(4,0,20,128,sea)+r(6,0,5,128,sky)+rep(7,u=>r(2,u*19,24,4,n))));
  }
  function launch(){
    return base()+r(43,0,234,98,k)+rep(12,j=>r(44+j*19,95,18,4,sea))+rep(42,j=>dot(43+j*103%234,j*43%87,1,w))+
      g(157,9,1,rep(2,j=>g(j*88-52,14,1,r(0,0,16,75,k)+rep(5,q=>l('M1 '+15*q+'l14 14m-14 0l14-14',orange,2))+r(2,0,2,75,y)+r(-2,73,20,3,k)))+
      r(-47,39,93,4,rose)+r(-47,68,93,4,rose)+r(-22,79,44,12,n)+r(-11,44,22,40,w)+r(4,44,7,40,sky)+r(-11,77,22,6,n)+
      p('M-11 45L-6 34L-6 23L0 8L6 23L6 34L11 45Z',w)+r(-1,0,2,17,orange)+r(-11,47,22,4,k)+r(-11,70,22,4,k))+
      party(158,123)+(embedded?'':frame(210,5,64,18)+type(242,18,'Apollo 1',10,w));
  }
  function blaze(){
    return terrain()+forest(26)+house(120,79)+
      rep(7,j=>g(78+j*14,41-7*(j%2),.85,p('M-9 0L-7-23L-3-17L2-34L10 0Z',rose)+p('M-6 1L0-23L6 1Z',y)+p('M-3 1L2-12L3 1Z',w)))+
      spriteAt(67,83,1)+spriteAt(176,82,2)+spriteAt(221,76,0)+tree(22,88)+tree(294,87)+
      frame(8,90,304,35)+g(31,108,.25,portrait(0,'worried'))+type(173,112,'Pożar!  Wszyscy na zewnątrz!',12,w);
  }
  function ice(){
    const floe=(x,y0)=>g(x,y0,1,o(0,0,48,20,sea)+o(0,-5,48,19,sky)+o(-3,-10,45,17,w));
    return r(0,0,320,128,sea)+rep(100,j=>r(j*137%320,j*13%127,j%9+3,1,sky))+
      rep(7,j=>g(j*53,1,1,p('M-39 29L5-18L43 30Z',sky)+p('M-27 16L1-15L34 18L13 8L7 16L-2 6Z',w)))+
      rep(3,j=>g(57+j*100,j===1?101:69,1,floe(0,0)+g(-16,-49,2.4,tile('....kkkkk..../...kvnnnnk.../..kvnwwwnnk../..knwkwkwnk../..knwwywwnk../.knwwyywwwnk./knnwwwwwwwnnk/knnwwwwwwwnnk/.knwwwwwwwnk./..knwwwwwnk../..knwwwwwnk../...knwwwnk.../...kkkkkkk.../..yyy...yyy..',{k,n,v,w,y:j===2?orange:y}))));
  }
  function fans(){
    const unit=r(-22,-22,44,44,k)+r(-20,-20,40,40,purple)+dot(0,0,18,n)+rep(3,j=>g(0,0,1,p('M-2 2Q-13-17 1-15Q11-13 3 2Z',sky),j*120))+dot(0,0,5,y);
    return base()+g(105,50,1.7,unit)+party(110,119)+frame(173,17,95,82)+g(220,57,.95,unit);
  }
  if(scene==='kit')return {sprite,portrait,frame,terrain,tree,house,base,forest};
  return '<g transform="scale(2.5)" shape-rendering="crispEdges">'+({face:portraits,body:map,bus:transit,ice,warehouse:blaze,pad:launch,fan:fans})[scene]()+'</g>';
}
