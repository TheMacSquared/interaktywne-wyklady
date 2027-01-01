// Sceny 800 × 318. Każda czwórka ujęć jest w kolejności plakat, arcade,
// izometria, JRPG. Współrzędne aktora podajemy przy stopach, rekwizytu w środku.
function storyFrame(style,id,source){
  const n='BEFG'.indexOf(style), B=n===0,E=n===1,F=n===2,G=n===3;
  const choose=(...choices)=>choices[n];
  const t=toolsFor(style,'kit','calm','lcShared');
  const {g,p,rect:r,rep,dot,type,l,o,bg,tint,screen}=t;
  const kit=artists[style](t);
  const [k,w,d,y,f,a]=paints[style];
  const sea=choose('#2d8080','#368acf','#416c79','#4173b5');
  const grass=choose('#689275','#339970','#656a40','#5aa351');
  const mid=choose('#85aca0','#7161a0','#827357','#8662a9');
  const wood=choose('#803825','#913f51','#71442e','#974e4e');
  const sky=choose('#f4e3b4','#8de5fa','#526869','#9de7ef');
  const labels=[...source.querySelectorAll('text')].map(q=>q.textContent.replaceAll('&','&amp;').replaceAll('<','&lt;'));
  const at=(x,h,s,content,angle=0)=>g(x,h,s,content,angle);
  const pose=(poses,content)=>{const [x,h,s,angle]=poses[n];return at(x,h,s,content,angle)};
  const rule=(x,h,width,color,weight=2)=>r(x,h,width,weight,color);
  const text=(x,h,str,size,color=w,max=760)=>type(x,h,str,Math.min(size,max/(Math.max(1,str.length)*.64)),color);
  const panel=(x,h,W,H,fill=w)=>B?r(x+6,h+6,W,H,k)+r(x,h,W,H,fill):
    E?r(x-4,h,W+8,H,k)+r(x,h-4,W,H+8,k)+r(x,h,W,H,fill)+r(x,h,W,4,a):
    F?r(x-5,h-5,W+10,H+10,k)+r(x-2,h-2,W+4,H+4,y)+r(x,h,W,H,fill)+rep(4,j=>dot(x+6+(j%2)*(W-12),h+6+(j>>1)*(H-12),3,wood)):
    kit.frame(x,h,W,H)+r(x+6,h+6,W-12,H-12,fill);
  const card=(x,h,W,lines,color=k,fill=w)=>panel(x,h,W,lines.length*24+16,fill)+lines.map((s,i)=>text(x+W/2,h+27+i*24,s,i?16:19,color,W-22)).join('');
  const layer=(x,h,W,H,content)=>'<svg x="'+x+'" y="'+h+'" width="'+W+'" height="'+H+'" viewBox="0 0 800 320" preserveAspectRatio="none" overflow="hidden">'+content+'</svg>';
  const pixel=(x,h,rad,c)=>E?rep(7,i=>r(x-rad*[.45,.76,.93,1,.93,.76,.45][i],h-rad+2*i*rad/7,2*rad*[.45,.76,.93,1,.93,.76,.45][i],2*rad/7+.25,c)):dot(x,h,rad,c);
  const shade=(x,h,W,H)=>tint(.34,o(x,h,W,H,k));
  const shine=(x,h,s)=>F?kit.spot(x,h,s,s*.8):tint(.18,dot(x,h,s*.6,w));
  const stairs=(x,h,N,width,c)=>rep(N,j=>r(x+j*width,h+j*width,width+1,width,c));
  function skyScene(night=false){
    if(B)return bg(night?k:w)+p('M0 0H760L0 225Z',d)+pixel(610,99,83,night?w:y)+tint(.46,p('M0 0H492L0 300Z',screen))+rep(5,j=>r(0,86+j*8,226-14*j,3,night?a:w));
    if(E)return g(0,0,2,kit.sky(night));
    if(F)return bg(night?'#15242c':sky)+kit.spot(571,94,420,310,night?1:0)+kit.spot(400,179,560,305,2);
    return bg(night?k:sky)+rep(7,j=>r(0,72+36*j,800,37,(night?['#28225c','#423475','#56417f']:['#7cc7e6','#7ba8dc','#8278bd'])[j%3]))+
      rep(7,j=>g(135*j-45,49+j*j*29%137,1,r(0,0,124,8,night?mid:w)+r(14,-8,86,9,night?mid:w)+r(36,-17,39,11,night?mid:w)));
  }
  const stars=()=>rep(42,j=>g(j*117%800,j*j*43%190,1,r(-1,-3,2,6,w)+r(-3,-1,6,2,w)));
  function water(top,color=sea){
    return r(0,top,800,320-top,color)+rep(43,j=>{
      const x=j*137%800,h=top+4+j*79%(310-top);
      return F?kit.top(x,h,12+j%16,3,j%3?d:a):G?g(x,h,1,p('M0 0H8V4H20V0H28V3H23V7H5V3H0Z',j%3?d:a)):
        r(x,h,(B?48:13)+j%21,j%2?2:4,j%3?d:a);
    });
  }
  function inside(lab=false){
    if(B)return bg(lab?d:wood)+p('M0 0H580L178 318H0Z',k)+dot(186,155,130,y)+tint(.48,p('M400 0H800V270Z',screen))+rep(6,i=>r(519,24+i*9,281,3,w))+p('M0 261L800 210V318H0Z',d);
    if(E)return bg(k)+rep(10,j=>g(80*j,0,1,r(2,7,76,233,d)+r(3,10,74,7,mid)+r(6,23,67,211,lab?'#384a74':'#694267')+r(8,29,60,4,k)))+
      rep(3,j=>r(58+280*j,0,121,13,mid)+r(64+280*j,13,110,6,w))+g(0,0,2,kit.ground());
    if(F)return kit.floor()+kit.wall(-10,80,1,6)+kit.wall(308,239,-1,10)+kit.spot(407,201,321,135,lab?1:0)+kit.torch(743,133);
    return bg(d)+rep(8,j=>rep(18,i=>r(i*45,j*40,44,39,lab?(i+j)%2?'#5c578f':'#58518a':(i+j)%2?'#a56251':'#985749')))+
      rep(11,j=>g(j*76,0,1,r(0,0,74,74,k)+r(3,0,68,64,wood)+r(7,3,60,52,mid)+r(11,7,52,42,d)+r(0,66,74,5,y)))+
      rep(2,j=>r(j*776,0,24,318,k)+r(4+j*776,0,16,318,mid));
  }
  function house(x,h,s=1){
    if(G)return g(x,h,s*1.1,kit.house(0,0));
    if(F)return g(x,h,s,kit.block(0,-30,65,41,60,'#a29170','#b38455',wood,
      r(7,10,15,23,k)+r(9,12,10,17,y)+r(35,21,21,39,k),r(10,9,17,20,k)+r(13,11,11,13,y))+
      p('M-41-70L-16-114L48-82L24-37Z',f)+p('M24-37L48-82L65-58Z',wood));
    return g(x,h,s,r(-41,-68,82,68,w)+r(23,-93,12,40,wood)+
      (E?rep(6,j=>r(-47+4*j,-66-5*j,94-8*j,6,j%2?f:wood)):p('M-51-65L-24-94H28L49-65Z',f))+
      r(-9,-32,18,32,k)+rep(3,j=>r(-32+25*j,-57,14,18,d))+r(-36,-30,17,19,d)+r(19,-30,17,19,d));
  }
  const city=()=>skyScene()+ (F?kit.floor()+rep(7,j=>house(j*123,100+34*(j%2),1.4)):
    G?g(0,0,2.5,kit.terrain()+kit.forest(29))+rep(5,j=>house(84+159*j,126,1.3)):
    E?g(0,0,2,kit.town()+kit.ground()):rep(6,j=>house(64+j*142,199+j*9,1.6))+p('M0 226L800 196V318H0Z',d));
  function person(x,h,H,j=0,m='calm',flip=false,role=''){
    const c=[f,sea,grass][j];
    const head=alternate(style,{artSlot:'head',person:j},m);
    const hat=role==='snow'?r(-23,-98,46,5,k)+r(-14,-126,28,30,k)+r(-14,-106,28,5,mid):
      role==='nurse'?r(-16,-107,32,12,w)+r(-3,-111,6,15,f)+r(-8,-106,16,5,f):
      role==='player'?p('M-32-95L-16-101L-10-113H18L24-102L35-96Z',k)+p('M-3-109Q-21-137-33-115Z',y):
      role==='post'?r(-19,-102,39,9,d)+r(-14,-94,40,4,k)+r(-24,-61,32,27,wood)+r(-20,-60,24,9,w):
      role==='galton'?p('M-14-90L-6-88L-4-72L-12-75ZM12-88L17-90L15-74L9-71Z',wood):
      role==='beard'?p('M-13-79L0-82L15-79L6-65L-9-67Z','#d4c6a9'):'';
    const body=B?p('M-18 0L-8-52H9L20 0H9L0-37L-9 0Z',k)+p('M-25-37L-17-72L1-80L17-68L22-36Z',c)+g(0,-80,.29,head)+p('M-16-65L-6-49L22-58L24-52L-10-39L-24-56Z',w):
      E?kit.actor(0,-6,j,false,6.1):F?kit.person(0,0,1,j):g(0,0,4.2,kit.sprite(j));
    return g(x,h,(flip?-1:1)*H/104,shade(0,0,27,4)+body+hat);
  }
  const bust=(x,h,s,j,m='calm')=>g(x,h,s,alternate(style,{artSlot:'profile',person:j,coat:[f,sea,grass][j]},m));
  function desk(x,h,s){
    if(F)return g(x,h,s,kit.block(-38,-60,157,92,42,'#ba854d',wood,k,r(12,10,129,4,y)));
    return g(x,h,s,r(-112,-41,224,43,wood)+r(-118,-48,236,10,y)+rep(4,i=>r(-101+i*55,-29,42,19,k))+r(-97,-26,34,4,w));
  }
  const sheet=(x,h,s,angle=0)=>g(x,h,s,r(-39,-45,82,99,k)+r(-42,-49,82,98,w)+r(-32,-40,42,7,f)+rep(7,j=>r(-31,-22+j*9,j===6?29:61,3,d)),angle);
  const mail=(x,h,s)=>g(x,h,s,r(-30,-18,60,36,w)+l('M-30-18L0 4L30-18M-30 18L-8 0M30 18L8 0',wood,2)+r(17,-14,9,8,f));
  const stack=(x,h,s)=>g(x,h,s,rep(5,j=>mail(j%2*4,-j*10,1)));
  function glass(x,h,s,content){
    if(G)return g(x,h,s,kit.frame(-101,-101,202,202)+r(-90,-90,180,180,w)+content);
    if(E)return g(x,h,s,r(-96,-80,192,160,k)+r(-80,-96,160,192,k)+r(-88,-74,176,148,w)+r(-74,-88,148,176,w)+content);
    if(F)return g(x,h,s,kit.spot(0,0,163,148,1)+panel(-93,-93,186,186)+content);
    return g(x,h,s,dot(0,0,98,k)+dot(0,0,94,y)+dot(0,0,89,w)+content);
  }
  const pointer=(x,h,s,angle)=>g(x,h,s,r(-5,-93,10,85,y)+r(-5,-100,10,12,f)+p('M-5-8H5L0 5Z',k),angle);
  const gauge=(x,h,H)=>g(x,h,1,r(-11,-H,22,H,w)+rep(Math.floor(H/7),j=>r(-11,-H+7*j,j%5?7:16,2,k)));
  const note=(x,h,s)=>g(x,h,s,sheet(0,0,.68,10)+pointer(3,17,.67,43));
  const table=(x,h,W,list)=>panel(x,h,W,list.length*27+19)+list.map((row,i)=>r(x+9,h+10+i*27,W-18,25,i%2?'#e1dabe':'#fff9e0')+text(x+W/2,h+29+27*i,row,17,k,W-23)).join('');
  let art='',caption=labels.at(-1);
  function stage(scene){art+=scene}
  function layout(...draw){return draw[n]()}
  function focus(poses,content){stage(pose(poses,content))}
  function tail(lines){caption=lines.filter(Boolean).join('   ·   ')}

  function plane(x,h,s,bomb=false,roll=0){
    if(bomb){
      // V1. Proste skrzydła, brak kabiny i silnik pulsacyjny nad ogonem.
      const plume=E?r(-166,-41,57,9,f)+r(-145,-41,36,5,y):p('M-110-48L-178-36L-110-30Z',f)+p('M-110-45L-151-37L-110-35Z',y);
      const tube=E?r(-113,-45,72,13,d)+r(-44,-49,48,20,k)+r(-40,-45,42,6,a)+r(-102,-32,13,35,d)+r(-14,-29,10,19,k):
        p('M-114-44L-49-46L-40-51H6V-26H-40L-49-32L-114-34Z',k)+p('M-111-42L-33-46H1V-40L-111-37Z',a)+p('M-108-34H-92L-75-3H-108ZM-17-33H-6V-8H-17Z',d);
      if(G)return g(x,h,s,p('M-47-92H-4L13 0L-4 92H-47ZM-119-43H-91L-86 43H-119Z',a)+
        rep(2,j=>r(-47,j?72:-82,43,9,f))+p('M-118-8L66-20L108-13L131 0L108 13L66 20L-118 8Z',w)+
        g(0,39,1,plume)+r(-118,-6,89,12,d)+r(-42,-11,52,22,k)+r(-38,-7,44,6,mid),roll);
      const wings=B?p('M-38-8L-62-64H-19L16-9ZM-47 4L-87 71H-32L17 4Z',mid):
        E?rep(5,j=>r(-36-j*5,10+j*6,56,6,j===4?f:mid)):
        p('M-53-104L-14-97L7-12L-34-10ZM-38 0L-62 111L-17 108L12 3Z',a);
      const body=E?r(-119,-9,223,18,w)+r(-22,-16,113,32,w)+r(104,-5,18,11,w)+r(-125,-4,45,8,d):
        p('M-120-6L-25-18H80Q108-18 134 0Q108 18 80 18H-25L-120 6Z',w)+p('M-119 0L128 2L97 13H-11Z',a)+p('M-127-2L-107-15H-86L-97 7H-128Z',d);
      return g(x,h,s,plume+tube+body+wings+r(76,-17,6,34,f),roll);
    }
    const jet=B?p('M-144-58L-109-54L-69-12L109-19L147-2L109 12L-133 9Z',w)+p('M-23 5L-109 74L-60 71L45 4Z',f)+p('M-55-12L-88-43H-62L13-15Z',a):
      E?r(-127,-15,253,30,w)+r(125,-9,16,15,w)+r(-127,-43,14,39,f)+rep(6,i=>r(-120+7*i,-39+5*i,16,7,w)+r(-9-9*i,6+i*7,53-i*5,9,mid)):
      F?p('M-138-36L-114-51L-82-14L117-17L148 0L118 11L-95 11Z',w)+p('M-109-3L142-2L117 12L-89 16Z',mid)+p('M-8 2L-96 68L-62 76L51 1ZM-31-13L-66-76L-41-79L23-14Z',a):
      p('M-140-14L-117-25L116-20L145 0L116 20L-117 25L-140 14L-119 0Z',w)+rep(2,i=>'<g transform="scale(1 '+(i?-1:1)+')">'+p('M-27 16L-69 76H-34L49 16ZM-122 5L-148 45H-128L-85 8Z',a)+r(-26,38,28,12,f)+'</g>');
    return g(x,h,s,jet+r(-78,-6,161,10,sea)+rep(14,i=>r(-76+i*11,-5,6,6,k))+
      p('M91-14H116L128-6H98Z',k),roll);
  }
  function suit(measure){
    if(E)return r(-64,-94,128,5,mid)+r(-4,-114,8,24,y)+rep(2,j=>g(j?1:-1,0,j?1:-1,
      r(0,-80,35,102,k)+r(6,0,33,102,k)+r(11,10,22,85,grass)+r(2,-74,28,79,grass)+
      rep(4,i=>r(28+i*7,-72+20*i,25,31,k)+r(26+i*7,-66+20*i,21,24,grass))+r(11,-48,14,12,y)))+
      r(-30,-14,60,8,wood)+(measure?r(-70,-50,140,4,y)+r(45,-1,4,103,y):'');
    if(F)return kit.top(0,79,35,35,k)+r(-3,-93,6,187,wood)+
      kit.skew(-1,-18,1,p('M-42-34L-20-62H15L62-37L78 25L54 25L29-21L38 102H9L-4 34L-7 114H-37L-30-14L-51 26L-70 21Z',grass)+
      p('M-18-60L-4-9L-13 96L-27 100L-23-23L-56 22L-66 16Z',d)+l('M-24-54L2-31L22-52M-27 11H32',y,5))+
      (measure?l('M-42-61L42-19M55 1V92',w,4):'');
    if(G)return g(0,0,1.22,kit.frame(-73,-96,146,193)+p('M-18-66L-51-49L-55-1L-30-4L-24-32L-26 72H-7L0 15L7 72H26L24-32L30-4L55-1L51-49L18-66Z',grass)+
      p('M-20-66L0-39L20-66L28-53L0-21L-28-53Z',y)+r(-24,0,48,9,wood)+r(-7,-3,14,12,y)+
      (measure?l('M-41-22H42M38 5V71',w,3):''));

    return l('M-57-79L0-104L57-79H-57M0-102Q22-122 0-127',y,4)+
      p('M-23-86L-50-74L-81 19L-58 27L-34-25L-39 103H-9L0 19L9 103H39L34-25L58 27L81 19L51-74L20-86Z',k)+
      p('M-20-81L-46-69L-75 15L-62 19L-29-44L-34 97H-15L0 3L12 97H34L29-44L62 19L75 15L46-69L17-81Z',grass)+
      p('M-21-83L0-55L21-83L27-73L13-52L0-54L-10-49Z',w)+r(-2,-55,4,58,w)+r(-31,-7,62,7,wood)+r(8,-42,17,13,y)+
      (measure?l('M-43-48H41M47-73L81 19M-49 8V100',y,4)+rep(5,j=>dot([-43,41,47,-49,-49][j],[-48,-48,-73,8,100][j],5,w)):'');
  }
  const feather=(x,h,s)=>g(x,h,s,p('M0 0Q-2-104 91-120Q77-58 39-41L43-55Z',w)+l('M-17 21L66-95',wood,3)+r(-35,14,37,29,k)+r(-31,12,30,6,y));
  const barley=(x,h,s)=>g(x,h,s,l('M1 0L-8-114',y,4)+rep(6,j=>g(-3-j,-24-j*13,1,p('M0 0L-17-8L-20-25L-4-15ZM1-2L16-13L18-29L3-19Z',y))),21);
  const barrel=(x,h,s)=>g(x,h,s,r(-31,-75,62,74,wood,12)+r(-24,-72,9,69,f)+o(0,-71,31,9,y)+o(0,-71,25,5,wood)+rep(3,j=>r(-32,-61+24*j,64,6,k)));
  const counter=(x,h,s)=>g(x,h,s,r(-88,-28,176,56,k)+r(-84,-24,168,48,wood)+rep(6,j=>dot(-67+27*j,6,12,y)+dot(-67+27*j,6,8,k)+r(-73+j*27,-20,12,9,w)));
  const vial=(x,h,s,label,grain=false)=>g(x,h,s,r(-23,-58,46,74,w,6)+r(-16,-76,32,24,w)+r(-20,-79,40,9,wood)+r(-19,-38,38,50,grain?y:sea)+
    (grain?rep(14,j=>dot((j*11)%32-16,(j*17)%40-34,2,wood)):'')+r(-30,-25,60,24,k)+text(0,-7,label,16,w,56));
  function people(coords,role=''){
    return coords.map(([x,h,H,j,m,flip],i)=>person(x,h,H,j,m,flip,i===0?role:'')).join('');
  }
  const duo=(role='')=>layout(
    ()=>bust(127,149,1.56,0,'speaking')+bust(663,146,-1.59,1,'listening'),
    ()=>person(126,256,105,0,'speaking',false,role)+person(665,256,98,1,'calm',true),
    ()=>person(112,201,138,0,'speaking',false,role)+person(674,254,144,1,'calm',true),
    ()=>person(238,252,117,1,'calm',true)+bust(94,172,1.43,0,'speaking'));
  // Winiety mają własne proporcje, dlatego składamy je bez rozciągania postaci.
  function strip(topic){
    const factory=topic.startsWith('plant-'),width=factory?900:840,H=factory?180:144;
    const room=factory||['lab','film','phone','course','marks','survey'].includes(topic);
    const shift=choose(0,-95,73,40);
    let out=layer(0,0,width,H,room?inside(true):city());
    const place=(x,h,s,v,angle=0)=>{out+=g(x,h,s,v,angle)};
    const hero=(x,h,j=1,face=false)=>person(x,h,choose(130,87,98,84),j,'calm',face);
    const fan=(x,h,on=true)=>panel(x-57,h-54,114,108,d)+g(x,h,2,alternate(style,{artSlot:on?'fan':'stopped'}));
    const boxAt=(x,h)=>F?kit.crate(x,h,1.8):
      g(x,h,1,r(-54,-55,108,58,wood)+rep(3,j=>r(-52,-53+j*19,104,15,y))+l('M-51-53L52 0M-51 0L52-53',d,5));
    const banana=p('M-51 0Q-16 20-3-19L-2-36H5L7-14Q31 3 49-7Q25 23 5 0L-9 24L-16 20L-12 3Q-34 20-51 0Z',y);
    const x=450+shift;
    if(factory){
      if(!['plant-outage','plant-fork'].includes(topic))out+=B?bust(134,94,1.2,2,'reading'):hero(E?721:F?140:191,157,2,E);
      if(F)out+=kit.crate(854,87,1.4)+kit.crate(840,156,1.25);
      if(G)out+=r(807,0,45,177,k)+rep(6,j=>r(811,j*29+2,37,24,mid)+r(817,j*29+6,25,5,a));
    }
    switch(topic){
      case 'ship':
        out=layer(0,0,840,144,skyScene()+water(227));
        place([318,504,350,499][n],G?76:109,G?1.32:.89,G?deckView():alternate(style,{artSlot:'liner'}),G?-6:B?-3:0);
        out+=p('M35 116L91 61L116 76L152 42L215 116Z',w);break;
      case 'school':case 'hotel':case 'pizza':{
        const pizza=topic==='pizza';
        out+=rep(pizza?2:1,j=>{
          const cx=pizza?258+328*j+shift*.5:x;
          return g(cx,127,1,(F?kit.block(0,-58,121,92,72,mid,wood,grass,
            r(46,27,29,44,k)+rep(2,i=>r(10+79*i,22,22,24,d)+r(14+79*i,26,14,16,y)),
            rep(3,i=>r(6+30*i,18,21,32,d)+r(9+30*i,21,15,23,y))):G?g(0,0,1.61,kit.house(0,0)):r(-123,-89,246,89,w)+
            (B?p('M-146-86L0-127L146-86Z',f):rep(6,i=>r(-138+i*5,-88-i*5,276-i*10,6,i%2?f:wood)))+
            rep(7,i=>r(-109+i*32,-51,20,39,sea))+r(-18,-45,36,45,k))+
            (pizza?dot(0,-79,32,y)+rep(6,i=>dot(Math.cos(i)*20,-79+Math.sin(i)*17,6,f)):
              topic==='hotel'?r(-66,-88,132,34,k)+text(0,-62,'HOTEL',23,y):dot(0,-82,22,d)+dot(0,-82,18,w)+l('M0-96V-82L12-76',k,4)));
        });
        if(!pizza)out+=hero(B?680:G?323:151,138,0);break;
      }
      case 'friends':
        out+=rep(8,j=>B?bust(64+j*102,82,1.02,j%3,'smile'):person(F?190+j*69:G?246+(j%4)*110:100+j*92,G?63+74*(j>>2):F?89+(j%2)*47:123,G?59:F?75:98,j%3,'smile',j>3));
        break;
      case 'film':
        out+=rep(2,j=>g(x-146+j*225,69,1,dot(0,0,66,k)+dot(0,0,58,mid)+rep(6,i=>dot(37*Math.cos(i*1.047),37*Math.sin(i*1.047),14,k))+dot(0,0,8,w)));
        place(x,94,.85,r(-92,-34,184,82,k)+rep(7,j=>r(-84+j*25,-26,13,16,w))+g(-92,-35,1,r(0,-22,184,22,k)+rep(7,j=>r(6+j*26,-19,13,16,w)),-14)+r(-67,18,134,3,w),B?-9:0);break;
      case 'lab':
        out+=rep(4,j=>vial(x-164+j*60,103,.81,'',false))+r(x-203,88,254,12,wood);
        place(x+138,79,1,l('M-7-43Q82 15 0 42H-36',w,17)+g(-3,-34,1,r(-12,-38,24,80,k)+r(-15,-29,30,39,mid),35)+r(-52,13,79,8,y)+r(-40,47,103,10,k));
        out+=hero(B?118:G?210:F?115:696,135,0,true);break;
      case 'phone':
        place(x-141,84,1,r(-48,-53,96,108,wood,24)+r(-38,-5,76,45,f,9)+r(-32,3,64,5,y));
        place(x+34,72,1.17,sheet(0,0,1.08,-7)+pointer(82,51,1.1,22));
        place(x+190,73,1,r(-31,-57,62,114,k,8)+r(-26,-47,52,84,sea)+dot(0,46,5,w),B?-18:0);break;
      case 'survey':case 'course':case 'marks':
        if(topic==='survey')out+=rep(3,j=>sheet(x+j*57-60,72,1.12,-14+14*j))+pointer(x+161,119,1.2,25);
        else out+=panel(x-160,6,320,117)+r(x-176,124,352,12,k)+rep(5,j=>r(x-139,19+j*19,topic==='marks'?260:173+j*13,12,j%2?a:mid))+
          (topic==='marks'?rep(5,j=>r(x-107+j*50,16,5,96,w)):r(x+106,84,29,25,grass));
        out+=hero(B?121:G?193:F?126:734,134,1,E);break;
      case 'plant-peel':
        out+=p('M345 74H565L751 180H184Z',mid)+l('M355 76L225 172M559 75L725 167',y,5)+boxAt(E?116:782,150);
        place(x,136,1.55,banana,-8);break;
      case 'plant-fork':
        place(x,138,1,r(-111,-60,192,50,y)+r(-116,-95,51,64,f)+r(-63,-123,91,9,k)+r(-63,-115,7,72,k)+person(-14,-38,75,1)+r(27,-115,8,72,k)+r(91,-128,13,118,k)+r(97,-11,140,9,k)+rep(2,j=>dot(-77+j*146,0,27,k)+dot(-77+j*146,0,12,mid))+boxAt(162,-13));
        break;
      case 'plant-radar':
        out+=rep(3,j=>g(x-172+j*173,71,1,panel(-76,-58,152,114,k)+rep(3,i=>'<circle r="'+(14+15*i)+'" fill="none" stroke="'+a+'" stroke-width="2"/>')+l('M0 0L28-32',a,4)+dot(-18,10,5,f)));
        place(x,143,1,beacon());break;
      case 'plant-alert':case 'plant-outage':case 'plant-offers':{
        const stopped=topic==='plant-outage';
        out+=rep(2,j=>fan(x-147+j*294,66,!(stopped&&j)));
        if(stopped)out+=card(x-58,44,116,['02:40'])+rep(2,j=>r(x-233+j*294,123,172,54,k)+text(x-147+j*294,145,j?'nr 2 stoi':'nr 1 pracuje',18)+text(x-147+j*294,168,'R = 0.9',16,y));
        else if(topic==='plant-alert')place(x,101,1.38,beacon());
        else out+=rep(2,j=>card(x-185+j*294,125,76,[j?'B':'A']))+hero(E?105:G?758:763,167,1,true);
        break;
      }
      case 'plant-pair':case 'plant-audit':
        out+=r(x-218,126,436,37,k)+rep(14,i=>dot(x-200+i*31,144,11,mid))+rep(3,j=>boxAt(x-135+j*135,122)+g(x-135+j*135,60,.62,banana));
        if(topic==='plant-pair')out+=hero(E?75:760,164,1,true);
        break;
      case 'plant-gauge':
        out+=r(x-205,116,430,23,sea)+r(x-10,63,21,62,sea)+dot(x,65,56,k)+dot(x,65,51,w)+rep(9,j=>g(x,65,1,r(-2,-46,4,10,k),30*j-120))+l('M'+x+' 65l27-23',wood,6)+g(x+128,127,1,p('M-41-28L41 28V-28L-41 28Z',y));break;
      case 'plant-sensor':
        out+=l('M'+(x-108)+' 89h202',a,6)+fan(x-109,88)+card(x+50,53,154,['śr. 82°C']);break;
      case 'plant-load':
        out+=r(0,0,900,23,y)+rep(24,j=>g(j*38,0,1,l('M0 21L19 3L38 21',wood,3)))+g(x,18,1,l('M0 0V39L-55 86M0 39L55 86',k,6)+shade(0,146,110,10)+boxAt(0,126));break;
      default:return '';
    }
    return out;
  }
  function beacon(){return shine(0,-14,68)+r(-27,-36,54,39,f,13)+r(-32,0,64,8,k)+r(-16,-28,7,22,y)}
  if(id.startsWith('vista-'))return strip(id.slice(6));

  switch(id){
    case 's0-a':
      stage(city());
      stage(layout(()=>bust(163,160,1.77,1)+stack(264,245,1.9),()=>kitMail(302,258,116),()=>kitMail(238,237,147)+kit.crate(111,225),()=>kitMail(546,219,98)+kit.tree(697,246,2)));
      focus([[555,147,1.16,-7],[617,119,.95,0],[603,156,1,5],[209,163,1.05,0]],
        panel(-140,-86,280,167)+text(0,-49,labels[0],26,k)+rep(2,j=>r(-107,-23+j*40,22,22,d)+r(-103,-19+j*40,14,14,w)+text(18,-6+40*j,labels[1+j],20,k)));
      tail([labels[4],labels[3]]);break;
    case 's0-b':
      stage(inside()+layout(()=>bust(584,150,-1.83,1,'smile'),()=>person(335,258,136,1),()=>desk(462,264,1.46)+person(618,214,124,1),()=>person(401,162,94,1)+desk(390,219,1)));
      stage(rep(3,i=>stack([529,52,396,546][n]+i*77,261-i%2*34,1.2)));
      focus([[213,140,1.15,-7],[573,129,1.12,0],[198,130,1.08,-8],[157,159,.98,0]],
        panel(-135,-100,270,200)+text(0,-66,labels[0],25,k)+rule(-119,-55,238,k,4)+text(0,-29,labels[1],19,wood)+
        rep(2,j=>text(-51,9+j*44,labels[2+j],19,k)+text(73,10+j*44,labels[4+j],30,j?d:wood)));
      tail([labels[7],labels[6]]);break;
    case 's1-a':
      stage(inside(true)+g([600,411,211,400][n],48,1,r(-88,-40,176,77,sky)+plane(0,0,.49)+r(-88,33,176,7,mid)));
      stage(layout(
        ()=>gauge(242,268,248)+person(333,268,241,2)+bust(667,177,-1.4,1,'reading')+note(541,209,1.1)+people([[52,266,138,1],[147,268,150,0]]),
        ()=>people([[91,257,115,2],[199,257,124,2],[401,257,157,2],[626,257,137,1,'reading',true]])+gauge(334,256,197)+note(571,205,.7),
        ()=>people([[88,178,107,2],[190,223,119,2],[416,204,141,2],[541,263,121,1,'reading',true]])+gauge(358,200,163)+note(490,205,.66),
        ()=>people([[300,238,93,0],[414,237,101,2],[572,155,105,2],[701,159,93,1]])+gauge(515,159,129)+bust(93,169,1.48,1,'reading')+note(189,217,1)));
      break;
    case 's1-b':case 's1-d':{
      const working=id==='s1-b';
      stage(inside(true));
      if(!working)stage(rep(8,j=>g(10+j*99,15,1,r(0,0,94,208,d)+r(6,5,81,200,mid)+rep(3,q=>r(23,18+7*q,43,3,k))+r(70,80,6,22,y))));
      focus([[224,154,1.14,-8],[401,151,1,0],[566,152,1,0],[381,143,.93,0]],suit(working));
      if(working)stage(layout(()=>bust(640,166,-1.6,0,'reading')+sheet(475,226,1.15,13),()=>desk(622,261,.91)+person(138,259,149,0)+sheet(646,162,1),()=>desk(256,249,1.4)+person(139,204,137,0)+sheet(274,155,.8,21),()=>person(550,202,102,0)+desk(602,264,1)+sheet(615,197,.8)+bust(94,187,1.3,0,'reading')));
      else stage(desk([586,163,228,578][n],266,.88)+card([418,464,48,459][n],62,293,labels.slice(0,2)));
      break;
    }
    case 's2-a':{
      stage(skyScene()+r(0,158,800,144,k));
      const tilt=[-7,0,32,8][n];
      stage(rep(2,j=>l('M0 '+(195+48*j)+'l800 '+tilt,j?f:'#4da8ed',13)));
      stage(rep(6,i=>{const x=69+132*i,h=151+tilt*x/800,j=[1,0,0,1,0,1][i];
        return l('M'+x+' '+h+'v'+(44+j*48),j?f:'#4da8ed',8)+house(x,h,[1.34,1.22,1.04,1.35][n])}));
      break;
    }
    case 's2-b':{
      if(F||G){
        stage(F?kit.floor():g(0,0,2.5,kit.terrain()+kit.forest(24)));
        const points=F?'M0 6L360 186L578 77L800 188V275L578 164L360 272L0 92Z':'M0 84H234V142H567V75H800V175H670V232H147V176H0Z';
        stage(p(points,sea)+p(F?'M360 186L578 77L800 188V275L578 164L360 272Z':'M402 142H567V75H800V175H670V232H402Z',wood)+
          l(F?'M73 87L225 163L191 129M225 163L181 159':'M47 132H181L162 120M181 132L162 144',w,5)+
          (F?g(159,157,1,text(0,0,labels[3],15),26):text(101,167,labels[3],15))+
          rep(3,i=>g([110,376,677][i],[101,192,124][i],1,r(-14,-57,28,66,k)+r(-8,-57,16,63,mid)))+
          card(38,13,170,[labels[0]])+card(293,92,164,[labels[2]])+card(549,15,236,[labels[1]]));
        break;
      }
      const h=[141,159,149,135][n],rise=[-47,0,63,28][n];
      stage(city()+g(0,h,1,'<g transform="skewY('+Math.atan(rise/800)*180/Math.PI+')">'+r(0,0,800,116,sea)+p('M390 0H800V116H422L512 82L410 59L480 28Z',wood)+l('M63 74H268L239 61M268 74L239 87',w,5)+text(168,101,labels[3],15)+
        rep(3,i=>r(133+i*252,-44,24,90,k)+r(138+i*252,-40,13,81,i===1?wood:w))+'</g>'));
      stage(card(25,h-78,205,[labels[0]])+card(300,h-79+rise/2,182,[labels[2]])+card(515,h-79+rise,260,[labels[1]]));break;
    }
    case 's2-c':
      stage(city());
      focus([[242,260,1.45],[586,257,1],[242,238,1.13],[529,215,.94]],r(6,-168,100,168,wood)+r(12,-160,88,160,k)+person(57,0,122,0,'speaking',true)+person(-68,0,133,1,'listening',false,'snow')+note(-27,-58,.48));
      stage(table([490,43,448,65][n],87,283,[labels[0],labels[1]+'   '+labels[3],labels[2]+'   '+labels[4]]));break;
    case 's3-a':
      stage(skyScene(true)+stars()+tint(.42,p(choose('M26 268L380 0H486ZM710 269L98 0H224Z','M88 243L490 0H564ZM730 241L313 0H208Z','M52 270L480 0H565ZM687 243L81 0H17Z','M142 246L389 0H434ZM631 248L275 0H211Z'),w)));
      if(F)stage(rep(11,i=>kit.block(64*i-20,196+i%3*19,67,44,93,k,d,'#223033',r(11,14,9,13,y),r(15,9,8,15,y))));
      else if(G)stage(r(0,218,800,102,k)+rep(10,i=>g(i*84,206-i%3*15,1,r(0,0,81,73,k)+rep(6,j=>r(j*8,18-j*6,82-j*16,6,d))+rep(3,j=>r(j*21+10,33,7,12,y)))));
      else if(E)stage(rep(14,i=>g(i*58,199-i*17%44,1,r(0,0,55,121,k)+r(4,-6,37,6,d)+rep(3,j=>r(7+j*14,12+j%2*22,6,9,mid)))));
      else stage(p('M0 238L141 171L296 225L398 165L562 210L800 122V320H0Z',k)+rep(9,i=>r(49*i,212-i*23%36,12,80,k)));
      focus([[546,261,1.5],[251,263,1.2],[600,233,1],[387,273,1.25]],r(-64,-56,128,65,d)+dot(0,-58,43,k)+r(-7,-119,14,45,k)+l('M0-135V-106M-9-127H9',y,4)+rep(7,j=>r(-50+j*16,-49,6,31,y)));
      stage(plane(...[[254,96,1.19,true,-14],[519,98,1,true,0],[227,126,.94,true,19],[588,115,.8,true,-16]][n]));break;
    // Mapy, wykres i siatka wyników są wspólną warstwą SVG z rs_scene().
    case 's3-b':
      stage(inside()+layout(
        ()=>bust(56,161,1.18,1,'worried')+bust(741,161,-1.15,0,'speaking'),
        ()=>people([[61,258,123,1],[741,258,130,0,'speaking',true]]),
        ()=>people([[57,249,131,1],[739,198,128,0,'speaking',true]]),
        ()=>bust(52,176,1.07,0,'speaking')+person(736,253,103,1)));
      break;
    case 's3-c':
      stage(inside(true)+r(0,267,800,51,k));
      break;

    case 's4-a':
      stage(skyScene()+layout(()=>p('M0 271L800 199V320H0Z',d)+bust(157,157,1.66,1,'reading')+barley(267,239,1.4),
        ()=>g(0,0,2,kit.ground())+person(488,257,124,1)+barley(533,217,.73),
        ()=>kit.floor()+person(561,203,144,1)+barley(601,153,.65),
        ()=>g(0,0,2.5,kit.terrain())+person(376,213,101,1)+bust(90,180,1.5,1,'reading')+barley(180,234,1)));
      focus([[562,210,1.04],[215,239,1.25],[259,168,1],[573,132,.83]],brewery());
      stage(rep(3,i=>barrel([516,605,240,454][n]+63*i,262-(i%2)*18,.98)));break;
    case 's4-b':
      stage(inside(true)+layout(()=>bust(130,152,1.7,1,'reading'),()=>person(695,259,145,1,'calm',true),()=>person(176,206,137,1),()=>bust(699,163,-1.47,1,'reading')+person(341,123,100,1)));
      stage(desk([491,316,413,314][n],270,2));
      stage(rep(4,j=>vial([331,134,284,156][n]+j*[113,118,92,102][n],[174,192,115,192][n]+j*[0,0,34,0][n],[1.35,1.48,1.09,1.25][n],labels[j],true)));
      stage(g([729,71,646,88][n],[231,145,176,132][n],.81,p('M-34 0L-41-38L-14-78L-26-96H22L11-78L39-38L33 0Z',y)+r(-19,-81,36,6,wood)+barley(-6,-11,.5)));
      tail([caption,labels[4]]);break;
    case 's4-c':
      stage(inside()+duo()+desk(387,276,1.6)+sheet(313,218,.94,-14)+counter(465,208,.88));break;
    case 's4-d':
      stage(inside()+barrel([76,711,116,694][n],253,1.66));
      focus([[380,137,1.07,-8],[347,137,1.06],[410,141,1,14],[566,141,1]],
        panel(-164,-115,328,230)+text(0,-82,labels[0],17,k)+rule(-134,-65,268,wood,3)+text(0,-25,labels[1],27,k)+text(0,6,labels[2],28,k)+text(0,46,labels[3],21,wood)+rep(4,j=>r(-118,62+j*9,230-j*8,3,mid)));
      stage(feather([619,575,641,84][n],205,1.1)+barley([53,79,141,276][n],190,1.22)+p('M'+[694,144,615,206][n]+' 165h56l-7 91h-42Z',k)+r([694,144,615,206][n],165,56,14,w));caption='';break;
    case 's5-a':{
      const h=[143,118,89,87][n];
      stage(skyScene()+water(h)+rep(3,i=>r(0,h+25+31*i,800,3,w))+r(0,h+107,800,100,grass));
      stage(rep(23,i=>r(i*36,h-16,6,124,k))+r(0,h-19,800,7,k));
      stage(card([353,87,492,273][n],h-49,251,labels.slice(0,2),wood));
      stage(layout(()=>bust(82,195,1.19,0,'worried')+bust(233,219,1,1,'worried'),()=>people([[539,261,116,1],[675,261,96,0,'worried',true]]),()=>people([[224,210,123,0],[344,254,123,1]]),()=>people([[142,258,94,0],[647,225,96,1]])));break;
    }
    case 's5-b':{
      stage(inside(true));
      const nurse=[161,549,245,565][n];
      stage(person(nurse,254,[203,134,145,110][n],1,'calm',n===1||G,'nurse')+rep(3,i=>person([420,95,432,151][n]+96*i,252-(F?i*30:0),[127,98,105,87][n],i,'calm',n===0||F)));
      const x=[267,458,323,477][n];
      stage(g(x,173,.85,r(-30,-9,60,18,w)+r(-20,-6,32,12,sea)+r(-47,-3,19,6,d)+r(30,-1,35,2,w),-25));
      stage(panel([583,612,38,602][n],20,162,112)+rep(2,i=>vial([629,658,84,648][n]+68*i,105,.93,labels[i])));break;
    }
    case 's5-d':
      stage(inside(true)+duo()+desk(407,276,1.08));
      focus([[400,112,1],[363,106,1.11],[366,91,.93],[561,124,.95]],panel(-185,-80,370,158)+text(0,-48,labels[0],19,k)+
        rep(2,i=>text(-90+i*181,9,labels[1+i],47,wood)+text(-90+i*181,39,labels[3+i],17,k,162)+text(-90+i*181,62,labels[5+i],15,k)));break;
    case 's6-a':{
      const [x,h,s]=[[730,230,226],[666,138,103],[633,109,155],[636,186,149]][n];
      stage(bg(k)+stars()+pixel(x,h,s,f)+tint(.55,pixel(x+s*.15,h-s*.09,.8*s,wood))+rep(5,j=>pixel(x-s*.56+j*.19*s,h+s*Math.sin(j)*.34,s*(.06+j*.01),f))+
        pixel(77,65,35,sea)+p('M49 61L72 37L89 51L73 68L81 87L59 70Z',grass));
      focus([[304,145,1.37,-28],[356,142,1.08,0],[333,146,1.21,26],[300,139,1.01,-48]],
        r(-128,-5,256,10,y)+rep(2,j=>g(-162+j*216,-31,1,r(0,0,111,62,w)+rep(18,q=>r(3+18*(q%6),3+19*Math.floor(q/6),15,16,sea))))+
        (F?kit.block(0,0,41,38,53,y,wood,f):r(-37,-31,74,63,y))+r(-19,-52,38,36,d)+p('M-51-75Q0-8 51-75Z',w)+l('M0-48V-90',y,4)+dot(0,-90,6,f));
      break;
    }
    case 's6-b':{
      const y1=[92,108,90,138][n],y2=[170,108,165,138][n];
      stage(inside(true)+l('M209 '+y1+'H402V'+y2+'H592',y,9)+rep(2,i=>g(181+432*i,i?y2:y1,1,r(-133,-74,266,145,k)+r(-54,70,108,16,mid)+card(-118,-59,236,labels.slice(i*3,i*3+3),w,d)+r(77,42,19,7,y))));
      stage(card(302,[191,194,193,23][n],194,labels.slice(6,8)));break;
    }
    case 's6-c':
      stage(inside(true)+duo());
      focus([[392,118,.95],[386,125,1.09],[360,103,.91],[532,113,1]],panel(-197,-94,394,192,k)+
        rep(7,i=>r(-162+i*51,-74,1,126,d))+rep(4,i=>r(-172,-62+36*i,336,1,d))+
        l('M-166 45Q-56-67 160-60',a,5)+l('M-166 45Q-49-67 160 14',y,5)+
        text(-93,77,labels[0],16,a)+text(87,77,labels[1],16,y));break;
    case 's7-a':
      stage(inside()+gauge([625,94,654,574][n],253,[234,186,181,165][n])+
        rep(5,j=>person([194,155,122,136][n]+j*[94,98,111,94][n],253-(F?(4-j)*26:G?j%2*104:0),
          [211,179,194,169,200][j]*[1,.76,.61,.49][n],[1,0,2,0,1][j]))+
        person([72,701,711,678][n],261,[197,158,138,125][n],1,'reading',!B,'galton')+note([121,653,662,630][n],193,.72));break;
    case 's7-d':
      stage(inside()+panel(215,12,564,255,'#1c4850')+
        person([101,106,108,97][n],256,[220,163,137,105][n],1,'speaking',false,'galton')+
        pointer(164,172,1.35,-118));
      break;
    case 's9-a':case 's9-d':{
      const file=id==='s9-d';
      stage(inside(true)+layout(()=>bust(165,153,1.73,file?1:0,'reading'),()=>person(666,257,131,0,'reading',true)+desk(622,262,1),()=>desk(232,249,1.2)+person(109,186,121,0),()=>bust(686,162,-1.42,0,'reading')+desk(225,252,.89)));
      if(file){
        stage(rep(2,i=>g([296,501,326,521][n],78+i*81,.85,
          r(-38,-26,76,52,y)+l('M-23 0H22L7-13M22 0L7 13',k,5),B?-15:0)));
      }
      const rows=file?labels.slice(0,6).map((s,j)=>j===2||j===3?labels[j+4]+'   →   '+s:s):[labels[0],...Array.from({length:5},(_,i)=>labels[1+2*i]+'      '+labels[2+2*i])];
      focus([[537,137,1.19],[291,132,1.17],[548,129,1.09],[307,132,1.15]],
        (file?rep(6,i=>r(-165,-92+i*31,330,30,wood)+dot(-151,-78+i*31,5,y)):r(-159,-103,318,206,k)+r(-65,98,130,16,mid))+table(-139,-90,278,rows));
      break;
    }

    case 'h1-a':case 'h1-b':case 'h1-c':{
      const collision=id==='h1-b',sink=id==='h1-c',line=collision?149:sink?193:217;
      stage(skyScene(true)+stars()+water(line));
      const iceX=collision?[545,556,543,552][n]:[682,686,703,703][n];
      stage(g(iceX,line,collision?1.13:sink?.45:.76,
        p('M-65 0L-32-53L-10-47L18-106L67-77L83 0Z',w)+p('M-35 0L18-106L32-45L65-72L83 0Z',a)+
        (collision?p('M-114 0H82L42 106L-29 89Z',mid)+p('M-114 0L0 0L-29 89Z',a):'')));
      const liner=G?deckView():alternate(style,{artSlot:'liner'});
      if(collision)stage(g(283,line,.96,(G?alternate(style,{artSlot:'liner'}):liner)+r(-138,3,308,46,wood)+rep(6,j=>r(-132+50*j,8,46,35,j>=3?'#3eaeea':k))+l('M130 51L116 27L146 36L126 12',y,5)));
      else stage(pose(sink?[[269,184,1.32,25],[367,167,1,18],[286,165,1.08,24],[493,138,1.29,20]]:
        [[251,215,1.44,-4],[327,216,1.14],[283,195,1.2,0],[360,155,1.33,-12]],liner));
      if(sink)stage(water(195)+boat(137,241,.96,true)+boat(504,269,1.28,true)+boat(705,224,.55,true));
      if(!sink&&!collision)stage(card([479,58,537,49][n],[24,27,23,24][n],151,labels.slice(0,2),wood));
      if(collision||sink)stage(card(sink&&G?32:455,collision?204:21,321,labels.slice(0,2)));
      break;
    }
    case 'h4-b':
      stage(inside()+panel(16,12,768,210,grass));break;
    case 'h4-a':{
      const faces=[2,4,6,3];
      stage(inside()+
        layout(()=>bust(121,160,1.44,0,'smile')+bust(674,143,-1.59,1,'listening')+p('M0 217L800 168V320H0Z',grass),
          ()=>person(124,255,140,0,'smile',false,'player')+person(666,255,140,1,'calm',true,'player')+desk(400,248,1.52),
          ()=>desk(396,249,1.37)+person(183,153,122,1,'calm',false,'player')+person(581,242,141,0,'smile',true,'player'),
          ()=>person(299,151,87,0,'smile',false,'player')+person(498,151,87,1,'calm',true,'player')+panel(174,151,452,113,wood)+bust(698,192,-1.35,1,'smile')));
      stage(rep(2,i=>g(52+i*699,257,1,r(-8,-44,16,44,w)+shine(0,-54,45)+p('M0-78Q-20-42 0-44Q13-44 0-78Z',y))));
      stage(rep(4,j=>g([258,264,271,260][n]+88*j,[228,148,127,210][n]+j*[-5,0,24,0][n],1.3,die(faces[j]),B?j*11-21:0)));
      stage(card(240,10,320,labels.slice(0,2)));break;
    }
    case 'h4-c':
      stage(inside()+layout(()=>bust(142,145,1.67,1,'reading'),()=>person(549,254,144,1,'reading',true,'player'),()=>person(204,214,124,1,'reading',false,'player'),()=>bust(90,169,1.55,1,'reading')));
      stage(desk(391,272,1.29)+counter(414,235,.95)+sheet(296,205,.74,-12)+feather(331,181,.91));
      stage(card([509,39,506,524][n],54,232,labels.slice(0,2)));caption='';break;
    case 'h5-a':case 'h5-d':{
      const drawn=id==='h5-d';
      stage(drawn?inside()+tint(.27,p('M120 0L61 279H382ZM654 0L350 268H761Z',w)):skyScene()+water(187));
      if(!drawn){
        focus([[234,190,1],[506,188,1.24],[254,175,.94],[548,182,1.07]],
          r(-110,-132,34,132,f)+p('M-116-131L-93-180L-70-131Z',grass)+r(-116,-134,46,26,w)+
          rep(7,j=>r(-62+33*j,-91,34,91,w)+r(-51+33*j,-76,12,14,d))+
          rep(7,j=>g(-58+33*j,-5,1,p('M0 0V-45L12-56L24-45V0Z',d))));
        stage(g([281,522,294,543][n],251,1,person(60,-10,74,1,'calm',true)+p('M-143-50Q-120-7 0-16Q110-8 143-54Q124 4 44 5H-68Q-121 2-143-50Z',k)+l('M79-54L-30 20',y,5)));
      }
      const dx=drawn?[171,646,214,621][n]:[635,152,644,165][n];
      const balls=labels.slice(0,drawn?17:18);
      stage(g(dx,131,1.09,(F?kit.block(0,78,59,61,73,mid,wood,k):p('M-75 114L-30 46H30L76 114Z',wood))+
        dot(0,0,105,y)+dot(0,0,98,k)+rep(4,j=>g(0,0,1,r(-94,0,188,3,mid),45*j))+
        balls.map((v,j)=>ball(Math.cos(j*2.4)*19*Math.sqrt(j+1),Math.sin(j*2.4)*19*Math.sqrt(j+1),.59,v)).join('')));
      if(drawn){
        const x=dx>400?234:558;
        stage(text(x,58,labels[17],24,w)+rep(5,j=>ball(x-144+j*72,125,1.39,labels[18+j]))+card(x-182,182,364,labels.slice(23,25)));
      }else tail([caption,...labels.slice(18,20)]);
      break;
    }
    case 'h5-c':{
      stage(city());
      const x=[612,180,616,409][n];
      stage(panel(x-120,33,240,151,d)+rep(9,j=>r(x-117+26*j,37,26,27,j%2?w:f))+text(x,94,labels[0],26)+text(x,160,labels[1],69,y));
      stage(rep(4,j=>person([82,339,121,257][n]+104*j,260-(F?j*23:0),[183,119,127,96][n]-j*4,j%3,j%2?'worried':'calm',E)+
        g([112,299,148,283][n]+104*j,[192,218,213,225][n]-(F?j*23:0),.7,r(-27,-13,54,26,a)+dot(0,0,9,grass),-21)));
      tail([caption,...labels.slice(2,4)]);break;
    }
    case 'h6-a':case 'h6-b':case 'h6-d':{
      const flood=id==='h6-b',high=id==='h6-d',crest=high?53:127,level=flood?93:high?157:179;
      if(G){stage(overheadDelta(flood,high));break}
      const x=[322,355,334,348][n];
      stage(skyScene(flood)+r(0,211,800,102,grass)+water(level)+r(x+44,level,800-x-44,318-level,grass)+
        g(x,crest,1,p('M-23 0H28L140 '+(267-crest)+'H-133Z',wood)+p('M-24 0H27L79 '+(266-crest)+'H-122Z',mid)+r(-24,0,56,7,grass))+
        house(602,224,1.08)+house(731,234,.92)+mill(513,227,.76)+gauge(62,254,219));
      if(flood)stage(r(x-46,119,124,83,sea)+water(171)+gauge(62,254,219)+p('M226 93Q314 45 419 100L503 192H275Z',sea)+l('M236 93Q329 47 411 100L489 184',a,6)+boat(604,235,1.1,true)+rep(32,i=>g(i*83%790,i*61%241,1,l('M0 0L-12 21',a,2))));
      else stage(rep(31,i=>g(490+i*47%301,243+14*(i%2),1,r(0,0,3,12,k)+dot(0,0,4,i%2?f:y))));
      const base=high?108:146;
      stage(l('M27 '+base+'H'+(x+21),w,3)+card(79,base-48,229,[labels[0]]));
      if(F&&!flood)stage(g(x-27,crest,1,p('M0 0L42-25L92-25L55 0Z',y)+p('M55 0L92-25L173 '+(243-crest)+'L140 '+(267-crest)+'Z',wood)));
      if(high)stage(r(29,53,x,3,y)+r(99,13,158,37,k)+text(176,39,labels[1],18,w)+rep(8,j=>r(x-42+j*12,129,7,3,k)));
      stage(card(452,9,330,labels.slice(-3,-1)));break;
    }
    case 'h7-a':
      stage(skyScene()+water(209)+p('M0 187L370 214L99 250L265 290H0Z',grass));
      stage(plane(...[[241,134,1.62,false,-19],[544,106,1.32],[228,136,1.22,false,16],[553,119,1.38,false,-12]][n]));
      focus([[627,145,1.16],[163,130,1.13],[623,137,1.12],[173,131,1.1]],glass(0,0,1,dot(0,0,58,d)+dot(0,0,50,sky)+rep(6,i=>g(0,0,1,l('M0-18V-77M-9-67L0-77L9-67',wood,4),60*i))));
      tail([caption,...labels.slice(0,2)]);break;
    case 'h7-b':
      if(F||G){stage(skyScene()+water(103)+transport());break}
      stage(skyScene()+p('M404 199L601 84L650 83L800 169V204Z',mid)+water(179)+r(397,0,6,282,k)+
        boat([169,124,184,237][n],221,1.33,false)+boat([622,649,538,564][n],245,1.27,false)+
        g([169,124,184,237][n],210,1,l('M0 0V-91L97-63V-4',k,5)+g(98,-6,.62,r(-57,-10,110,33,w)+rep(4,i=>dot(-36+i*20,0,6,k)),24))+
        card(41,15,304,labels.slice(0,2))+card(454,15,304,labels.slice(2,4)));break;
    case 'h7-c':
      if(F){stage(inside(true)+deckTest());tail([caption,...labels.slice(0,2)]);break}
      stage(inside(true));
      focus([[220,178,1],[542,185,1],[257,177,1],[549,181,.98]],r(-204,-54,408,145,mid)+plane(0,-9,1.04)+tint(.74,r(-199,-17,398,96,sea))+r(-210,63,420,9,k)+person(-165,64,100,2)+person(166,64,109,1,'calm',true));
      focus([[642,138,1.19],[150,144,1.17],[637,126,1.08],[163,134,1.08]],glass(0,0,1,r(-37,-31,74,73,k)+r(-30,-25,59,59,sea)+l('M37-31L57-45L49-52L67-58',wood,5)));
      tail([caption,...labels.slice(0,2)]);break;

    case 'h8-a':case 'h8-b':case 'h8-c':case 'h8-d':{
      const descent=id==='h8-b',eruption=id==='h8-c',landing=id==='h8-d';
      stage(skyScene(true)+stars()+water(230));
      if(landing)stage(rep(27,i=>r(i*31,242-i*7%37,28,63,k)+r(4+i*31,246-i*7%37,7,5,y))+p('M206 291L365 232H426L601 291Z',d)+rep(7,i=>r(391,235+i*8,10,4,w)));
      if(eruption||descent||landing)stage(rep(15,i=>pixel(i*59,landing?-19:46+13*Math.sin(i),landing?58:85,mid)));
      if(eruption){
        if(G||F){
          const xx=F?579:194;
          stage(g(xx,250,1.5,mountain())+rep(7,j=>pixel(xx+12*Math.sin(j),112-j*13,21+4*j,mid))+
            plane(409,79,.58,false,F?18:-44)+panel(F?24:571,69,195,181,k)+
            g(F?122:671,163,2.51,alternate(style,{artSlot:'stopped'}))+rep(31,i=>dot((F?41:588)+i*17%104,98+i*23%132,3,y)));
          tail([caption,...labels.slice(0,2)]);break;
        }
        const x=E||G?569:209;
        stage(g(x,266,1,p('M-215 0L-34-134H28L190 0Z',wood)+p('M-138 0L-30-137L-11-104L7-127L91 0L-3-88Z',f)+rep(6,i=>pixel(15*Math.sin(i),-151-i*16,31+i*5,mid)))+
          plane(394,73,.51,false,7)+glass(798-x,161,1.08,g(0,0,2.7,alternate(style,{artSlot:'stopped'}))+rep(22,j=>dot(-78+j*17%98,j*31%100-49,3,wood))));
        tail([caption,...labels.slice(0,2)]);
      }else{
        stage(F?engineView(!descent):pose([[397,154,1.19,descent?16:-7],[400,154,1,descent?8:0],[398,151,1.02,descent?17:9],[397,147,.95,descent?13:0]],jumbo(!descent)));
        stage(card(23,16,232,[labels[0]]));
      }
      break;
    }
    case 'h10-a':
      stage(skyScene(true)+stars()+r(0,238,800,49,mid));
      focus([[266,260,1],[522,266,1.02],[225,227,.87],[532,243,.94]],gantry()+shuttle());
      focus([[617,137,1.22],[177,132,1.16],[604,141,1.21],[181,137,1.18]],glass(0,0,1,r(-52,-53,47,105,mid)+r(17,-53,29,106,d)+rep(2,i=>dot(6,5+i*29,10,k))+l('M5-47V-9M-2-17L5-8L13-17',wood,3)+text(1,-60,labels[0],13,k)+text(11,58,labels[1],12,k)+text(11,71,labels[2],11,k)));
      tail([caption,...labels.slice(3,5)]);break;
    case 'h10-b':
      stage(inside(true)+p('M0 157L92 28L208 134L251 77L366 170H0Z',mid)+p('M43 98L92 28L151 82L95 58Z',w)+g(710,166,.61,gantry()+shuttle())+
        r(398,0,5,280,k)+r(501,14,132,34,k)+text(567,39,labels[0],20)+
        rep(2,j=>g(j*403,0,1,layout(()=>bust(193,175,j?-1.31:1.31,j,j?'worried':'speaking')+person(j?330:47,261,116,2),
          ()=>person(93,253,115,2)+person(233,256,141,j,'worried',!!j)+desk(193,270,.97),
          ()=>desk(185,268,1.17)+person(64,186,107,2)+person(292,229,125,j,'worried',!!j),
          ()=>person(97,222,107,j)+person(240,197,107,2)+desk(158,270,1.08))))+
        l('M178 219Q243 313 389 237T596 220',y,5)+rep(2,j=>g(183+410*j,213,1,p('M-42 5L-33-14H31L44 5L25 12L17-3H-17L-25 11Z',f)))+
        card(282,50,229,labels.slice(1,3)));break;
    case 'h10-c':
      stage(skyScene()+water(241)+g([261,553,216,506][n],277,.43,gantry())+rep(22,i=>pixel(122+i*89%590,270-i%4*11,21+i%4*8,w)));
      focus([[272,170,.68,19],[510,152,.55],[311,166,.61,26],[488,151,.56,-9]],p('M-28 0L-64 203H49L25 0Z',y)+p('M-16 0L-44 210H32L17 0Z',w)+shuttle());
      stage(card(E||G?17:432,23,344,labels.slice(0,2)));break;
    default:return '';
  }
  if(caption)art+=r(0,282,800,36,k)+r(0,281,800,3,y)+r(14,294,12,12,f)+text(400,307,caption,17,w,730);
  return art;

  function deckView(){
    return shade(-3,9,175,48)+p('M-161-28L-116-44H108L174-8V8L108 44H-116L-161 28Z',k)+
      p('M-157-21L-114-37H101L161 0L101 37H-114L-157 21Z',w)+
      r(-117,-27,207,54,wood)+r(-109,-21,190,42,mid)+
      rep(4,j=>g(-83+j*47,0,1,dot(0,0,16,k)+dot(0,0,13,y)+dot(0,0,8,k)))+
      rep(9,j=>r(-109+j*24,-35,16,6,f)+r(-109+j*24,29,16,6,f))+
      p('M94-24L130 0L94 24Z',d)+l('M-177-31L-196-38M-178-17L-239-22M-177 6H-213M-174 25L-224 35',a,4);
  }
  function overheadDelta(flood,high){
    // W widoku mapy brzeg biegnie pionowo, stąd osobna łata poziomu wody.
    const level=flood?88:high?154:180;
    return g(0,0,2.5,kit.terrain())+rep(4,j=>house(494+179*(j%2),119+138*(j>>1),1.2))+
      r(0,0,322,284,sea)+rep(37,j=>r(12+j*49%294,4+j*61%270,12,4,a))+
      rep(10,j=>g(304,30*j,1,r(0,0,high?95:58,31,wood)+r(4,0,high?82:50,31,y)+r(11,3,high?62:34,26,mid)))+
      (flood?tint(.74,water(75))+boat(511,199,1,true)+r(260,97,163,32,sea):mill(407,205,.59))+
      panel(23,14,259,249,k)+gauge(53,249,210)+r(68,level,200,246-level,sea)+
      r(35,high?130:153,220,3,w)+text(164,high?122:143,labels[0],14,w,196)+
      r(74,high?61:117,184,6,y)+(high?text(162,51,labels[1],16)+rep(9,j=>r(75+20*j,145,9,3,y)):'')+
      card(440,203,340,labels.slice(-3,-1));
  }
  function engineView(on){
    const jet=g(0,0,1,p('M-201 5L-134-32L-62-49L7-35L187 29L215 54L177 67L96 47L-43-4L-128-7Z',mid)+
      p('M-181-20L-127-64L-49-75L197 22L222 43L201 53L-38-25L-120-36Z',w)+
      p('M-145-39L-162-112L-133-104L-74-53Z',f)+
      p('M-36-44L37-117L92-109L51-15Z',a)+p('M-27-13L-164 63L-103 76L74 17Z',a)+
      rep(12,j=>dot(-72+19*j,-44+7*j,4,k))+p('M144 19L178 31L202 44L169 41Z',k)+
      rep(4,j=>g(...[[-125,70],[-59,49],[64,-56],[84,-91]][j],.93,r(-20,-14,31,27,d)+g(6,0,.72,alternate(style,{artSlot:on?'fan':'stopped'}))))+
      (!on?l('M-134 71L79 17M169 39L214 49',a,4):''));
    return kit.spot(378,153,220,117,1)+g(358,on?156:142,1.04,jet,on?-5:12)+
      g(682,85,1,panel(-91,-66,182,132,k)+rep(4,j=>g(-39+78*(j%2),-28+57*(j>>1),1,alternate(style,{artSlot:on?'fan':'stopped'}))));
  }
  function deckTest(){
    return kit.block(370,100,245,200,56,sea,d,mid)+kit.skew(346,91,1,
      r(-126,-51,323,70,k)+r(-117,-47,306,63,sea)+r(-86,-35,249,27,w)+rep(10,j=>r(-73+j*22,-27,11,11,d)))+
      person(101,158,114,1)+person(636,251,119,2)+glass(670,85,.81,
        r(-38,-40,76,80,d)+r(-31,-33,62,66,sea)+l('M38-40L57-45L56-59L70-61',wood,6));
  }
  function mountain(){
    return p('M-105 0L-26-96H26L105 0Z',wood)+p('M-69 0L-24-95L-6-75L11-95L49 0L0-56Z',f);
  }
  function transport(){
    const x=F?181:88,h=F?174:148;
    return g(x,h,1,boat(0,0,1.01,false)+l('M0-30V-108L116-78V-13',k,5)+g(113,-21,.64,r(-48,-14,94,34,w)+rep(4,i=>dot(-34+21*i,0,6,k)),31))+
      g(680,144,1,mountain())+boat(578,217,1.22,false)+
      l('M240 210L312 178L438 179L480 200',w,2)+rep(7,i=>dot(303+24*i,179,5,y))+
      card(14,212,296,labels.slice(0,2))+card(451,15,304,labels.slice(2,4));
  }

  function kitMail(x,h,H){return person(x,h,H,1,'calm',false,'post')+mail(x+36,h-58,.66)}
  function brewery(){
    return rep(2,i=>r(-112+i*46,-166,26,145,wood)+r(-116+i*46,-163,34,11,y))+
      (F?kit.block(0,-50,134,116,103,mid,wood,k):r(-132,-105,265,105,wood)+rep(3,i=>g(-132+87*i,-105,1,p('M0 0L89-42V0Z',d))))+
      r(-119,-82,235,41,k)+text(-3,-53,labels[0],26,w)+rep(9,j=>r(-118+j*27,-35,16,25,y));
  }
  function boat(x,h,s,rescue){
    return g(x,h,s,(rescue?rep(5,j=>g(-51+j*24,0,1,r(-9,-32,20,24,j%2?f:y)+pixel(1,-36,8,w))):
      r(-47,-46,72,42,w)+r(-40,-39,45,13,sea)+r(-39,-69,9,25,k))+
      p('M-89-17H91L67 5H-65Z',wood)+r(-81,-18,165,5,y)+(rescue?l('M-11-24L51 13',y,4):''));
  }
  function die(num){
    const tiles=[[],[4],[0,8],[0,4,8],[0,2,6,8],[0,2,4,6,8],[0,2,3,5,6,8]];
    return (F?kit.block(0,-8,24,24,13,w,wood,mid):r(-19,-18,40,42,wood,B?8:0))+
      r(-20,-20,40,39,w,B?8:0)+tiles[num].map(q=>pixel((q%3-1)*11,((q/3|0)-1)*11,4,num===6?'#b9231b':k)).join('');
  }
  function ball(x,h,s,num){return g(x,h,s,dot(0,0,24,k)+dot(0,-2,22,num==='53'?y:w)+text(0,6,num,21,k))}
  function mill(x,h,s){return g(x,h,s,p('M-25 0L-11-86H11L25 0Z',w)+r(-6,-27,12,27,d)+rep(4,j=>g(0,-78,1,r(-6,-75,13,60,wood)+r(-2,-24,5,24,k),32+90*j))+dot(0,-78,9,y))}
  function jumbo(on){
    const engine=alternate(style,{artSlot:on?'fan':'stopped'});
    return rep(2,j=>'<g transform="scale('+(j?-1:1)+' 1)">'+
      (E?rep(15,i=>r(20*i,4-3*i,22,17-i*.6,w)):G?p('M0-51L285 33L293 57L0 1Z',w)+p('M0-11L286 50L280 65L0 4Z',mid):
      F?p('M0-34L277-77L299-65L0 7Z',mid)+p('M0-17L270-73L298-65L0 17Z',w):p('M0 22L290-46L274-20L0 40Z',w))+
      rep(2,i=>g(101+i*108,G?61+i*21:F?5-i*16:37-i*18,1,r(-9,-41,18,35,d)+g(0,0,1.19,engine)))+
      (!on?l(G?'M38-40L286 37':F?'M40-33L275-73':'M41 8L289-40',a,5):'')+'</g>')+
      (G?p('M0-118L32-68V89L0 122L-32 89V-68Z',w)+p('M-102 99L0 56L102 99L0 91Z',f)+r(-21,-65,42,16,k):
       r(-9,-107,18,91,f)+pixel(0,0,54,w)+p('M-51 9L0 17L51 9L36 42L0 55L-36 42Z',d)+p('M-37-15L-20-32H20L37-15H7V-27H-6V-15Z',k)+(!on?l('M-48-25Q0-87 48-25',a,6):''));
  }
  function shuttle(){
    if(G)return rep(2,i=>g(i?37:-37,0,1,r(-11,-150,22,148,k)+r(-8,-146,16,136,w)+r(-7,-164,14,24,mid)+r(-9,-42,18,8,f)))+
      r(-20,-192,40,169,f)+r(-14,-204,28,150,y)+r(-8,-216,16,16,y)+
      rep(2,i=>'<g transform="scale('+(i?-1:1)+' 1)">'+p('M0-174L18-126L21-84L84-37V-14L0-28Z',w)+p('M0-102L28-29L78-21L78-14L0-23Z',sea)+'</g>')+
      r(-10,-142,20,14,k)+r(-5,-85,10,78,k);
    if(F)return kit.block(-6,-19,44,41,12,mid,k,d)+g(12,-5,1,r(-23,-196,43,177,wood)+r(-21,-196,19,167,f)+p('M-23-196L0-233L20-196Z',f)+
      rep(2,j=>g(j?33:-29,j?9:-18,1,r(-12,-162,24,143,mid)+r(-10,-156,13,130,w)+p('M-12-162L0-193L12-162Z',w)+r(-12,-62,25,7,k)))+
      p('M-84-50L-35-113L-25-158L-6-137L-7-84L27-12L-18-32Z',w)+p('M-25-158L-6-137L-7-84L27-12L-18-32Z',mid)+r(-32,-129,18,11,k));
    if(E)return rep(2,j=>g(j?32:-32,0,1,r(-10,-168,20,163,w)+r(-6,-181,12,14,w)+r(-10,-52,20,8,k)))+
      r(-20,-211,40,204,f)+r(-15,-222,30,17,f)+r(-8,-232,16,16,y)+rep(9,j=>r(-8-j*6,-130+j*12,16+j*12,13,w))+r(-12,-99,24,13,k)+r(-7,-68,14,55,d);

    return p('M-26-12V-197L0-240L27-197V-12Z',f)+rep(2,j=>g(j?37:-37,0,1,p('M-10-12V-166L0-192L10-166V-12Z',w)+r(-10,-52,20,7,k)+r(-13,-12,26,12,k)))+
      p('M-59-22L-18-91L-14-142L0-161L14-142L18-91L59-22L13-33L0-7L-14-33Z',k)+p('M-46-31L-13-92L-10-142L0-151L11-140L12-92L46-31L0-45Z',w)+r(-10,-127,21,9,sea);
  }
  function gantry(){return rep(5,j=>g(-126,-43-j*42,1,r(0,0,54,42,d)+l('M0 0L54 42M0 42L54 0M0 0V42M54 0V42',mid,5)+r(0,0,92,5,y)+rep(4,i=>g(14*i,5,1,p('M0 0H7L3 18Z',w)))))}
}
