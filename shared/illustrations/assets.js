// Elementy rysowane przy tych samych punktach zaczepienia co rs_* i lcStory.
function toolsFor(style,scene,mood,uid){
  const ink='#142842';
  const rep=(n,fn)=>Array.from({length:n},(_,i)=>fn(i)).join('');
  const g=(x,y,s,b,r=0)=>'<g transform="translate('+x+' '+y+') rotate('+r+') scale('+s+' '+Math.abs(s)+')">'+b+'</g>';
  const p=(d,f)=>'<path d="'+d+'" fill="'+f+'"/>';
  const l=(d,c=ink,w=2)=>'<path d="'+d+'" fill="none" stroke="'+c+'" stroke-width="'+w+'" stroke-linecap="round"/>';
  const rect=(x,y,w,h,c,r=0)=>'<rect x="'+x+'" y="'+y+'" width="'+w+'" height="'+h+'" rx="'+r+'" fill="'+c+'"/>';
  const o=(x,y,rx,ry,c)=>'<ellipse cx="'+x+'" cy="'+y+'" rx="'+rx+'" ry="'+ry+'" fill="'+c+'"/>';
  const dot=(x,y,r,c)=>o(x,y,r,r,c);
  const plain=b=>'<g stroke="none">'+b+'</g>';
  const type=(x,y,t,size,c=ink)=>'<text stroke="none" x="'+x+'" y="'+y+'" font-size="'+size+'" font-weight="750" font-family="system-ui,sans-serif" text-anchor="middle" fill="'+c+'">'+t+'</text>';
  const bg=c=>plain(rect(0,0,800,320,c));
  const moods=mood==='mix'?['smile','speaking','worried']:[mood,mood,mood];
  const screen='url(#'+uid+'dots)';

  const defs='<defs><pattern id="'+uid+'dots" width="5" height="5" patternUnits="userSpaceOnUse" patternTransform="rotate(22)">'+dot(2,2,1.25,ink)+'</pattern><pattern id="'+uid+'hatch" width="5" height="5" patternUnits="userSpaceOnUse" patternTransform="rotate(35)">'+rect(0,0,1,5,ink)+'</pattern></defs>';
  const tint=(a,b)=>'<g opacity="'+a+'" stroke="none">'+b+'</g>';
  return {scene,moods,g,p,rect,rep,dot,type,l,o,bg,tint,screen,uid,defs};
}
const artists={B:posters,E:arcade,F:isometric,G:jrpg};
const paints={
  B:['#152e32','#f6e8bf','#246466','#f4aa2e','#bf4322','#86ae98'],
  E:['#191834','#fff8d5','#333361','#ffce55','#de4952','#79e4b7'],
  F:['#151a1d','#eee2bd','#394247','#d8a85e','#ac5934','#88efc0'],
  G:['#191738','#fff9e2','#433575','#ffc55b','#cb4e76','#81e2eb']
};
let sequence=0;
function alternate(style,data,expression){
  const {artSlot:kind,role,coat}=data;
  const uid='lcAlt'+(++sequence);
  const mood=({pleased:'smile',tired:'worried',distressed:'worried'})[expression]||expression||'calm';
  const t=toolsFor(style,'kit',mood,'lcShared');
  const {g,p,rect:r,rep,dot,type,l,o,bg,tint,screen}=t;
  const [ink,paper,deep,sun,fire,light]=paints[style];
  const kit=artists[style](t);
  const i=Number(data.person)||0;
  const color=coat||[fire,deep,light][i];
  const B=style==='B',E=style==='E',F=style==='F',G=style==='G';
  function panel(x,y,w,h,body){
    return '<svg x="'+x+'" y="'+y+'" width="'+w+'" height="'+h+'" viewBox="0 0 800 320" overflow="hidden" preserveAspectRatio="none">'+body+'</svg>';
  }
  function portrait(){
    const face=B?g(3,-30,.49,kit.mask(i)):
      F?g(4,-29,.46,kit.portrait(i)):
      G?g(0,-29,1.15,kit.portrait(i,mood)):
      g(-57,-80,10,kit.hero(i,0,true)+
        (mood==='speaking'?r(7,6,2,1,ink):mood==='smile'?r(7,6,2,1,paper):mood==='worried'?r(7,6,2,.5,fire):''));
    const torso=E?r(-53,9,99,114,ink)+r(-43,2,79,111,color)+r(-55,18,14,83,fire)+r(-31,5,55,14,sun)+r(-14,17,13,39,sun)+r(16,54,13,13,paper):
      p('M-65 123L-54 23L-19 1H22L45 22L55 123Z',color)+
      p('M-65 123L-54 23L-32 48L-27 123ZM33 35L46 27L55 123H21Z',deep)+
      p('M-40 16L-20-4L3 15L22-4L40 17L11 44L4 23L-9 44Z',B?paper:sun)+
      (B?tint(.5,p('M-55 23L-22 49L20 123H-65Z',screen)):l('M5 38V121M-40 69H-12',sun,3));
    return kind==='head'?face:torso+face;
  }
  function figure(){
    const j=({student:0,phone:1,friend:1,patrol:2,survey:1})[role]??i;
    const h=kind==='actor'?100:158;
    if(E)return kit.actor(0,-h/17,j,false,h/17);
    if(G)return g(0,0,h/24,kit.sprite(j));
    if(F)return kit.person(0,0,h/100,j);
    return g(0,0,h/158,p('M-18-80H16L21 0H2L-2-58L-12 0H-32Z',ink)+
      p('M-31-68L-25-114L1-131L23-113L20-73Z',color)+
      p('M-31-68L-25-114L7-74ZM-9-124L3-96L13-123Z',deep)+
      g(1,-139,.18,kit.mask(j))+p('M-28-109L-17-85L19-91L21-81L-24-73L-36-102Z',fire)+
      (role==='phone'?p('M16-140L23-142L30-113L24-112Z',ink)+l('M24-118L30-86L4-81',sun,8):''));
  }
  function street(){
    if(B)return bg(paper)+p('M0 0H800L0 233Z',deep)+dot(539,90,81,sun)+
      rep(7,j=>r(0,32+j*13,331,4,paper))+p('M0 210L800 146V320H0Z',light)+
      tint(.45,p('M0 210L800 146V320H0Z',screen))+p('M0 297L800 264V320H0Z',ink);
    if(E)return g(0,0,2,kit.sky()+kit.town()+kit.tree(37,34)+kit.lamp(263)+kit.ground());
    if(G)return g(0,0,2.5,kit.terrain()+kit.forest(36)+kit.house(70,80)+kit.house(177,70)+kit.house(286,75)+kit.tree(128,97)+r(0,109,320,19,'#dca166')+r(0,111,320,16,'#f1cb85'));
    return kit.floor()+kit.wall(0,78,1,6)+kit.wall(312,234,-1,10)+kit.torch(728,166)+
      kit.crate(59,228)+kit.crate(99,246)+kit.spot(552,287,278,132);
  }
  function vehicle(){
    // Pozycja tablicy jest stała. Jej treść pochodzi z bieżącego losowania.
    const wheel=E?p('M-20-10H-12V-18H12V-10H20V10H12V18H-12V10H-20Z',ink)+r(-10,-10,20,20,paper)+r(-5,-5,10,10,deep):
      dot(0,0,21,ink)+dot(0,0,14,G?sun:paper)+dot(0,0,9,deep)+dot(0,0,4,G?fire:paper);
    const axles=offset=>rep(3,j=>g(41+offset+j*111,105-offset*.25,1,wheel));
    const rider=(x,h,j)=>g(x,h,1,E?r(-6,-13,12,12,paper)+r(-6,-15,12,5,ink)+r(-9,0,18,6,j?fire:deep):
      dot(0,-6,7,paper)+p('M-8-4Q-9-20 8-11L7-8H-3L-6-3Z',ink)+p('M-12 8Q0-8 12 8Z',j?fire:deep));
    const windows=rep(3,j=>g(7+j*111,28,1,
      (G?rep(2,i=>r(35*i,0,32,38,ink,12)+r(35*i+3,4,26,31,light,10)):
      r(0,0,68,38,ink)+r(3,3,62,31,F?'#83a4a1':light)+
      (B?p('M3 3H58L3 26Z',paper):E?r(4,4,32,5,paper):l('M5 5H62',paper,2)))+
      rider(16,26,j%2)+rider(50,26,1-j%2)+r(32,0,4,37,ink)+
      (j===2?'':r(74,-3,34,81,ink)+rep(2,i=>r(77+i*15,1,13,70,deep)+r(78+i*15,5,11,32,light))+r(77,73,28,3,sun))));
    const shell=B?p('M0 104V30L17 12H373L389 23L400 94L384 109H7Z',fire)+p('M0 69H319L229 105H0Z',sun)+tint(.44,r(0,69,316,37,screen)):
      E?r(0,20,394,88,ink)+r(8,12,378,8,ink)+r(60,4,120,8,deep)+r(4,20,312,84,sun)+r(4,68,312,24,color)+rep(5,j=>r(8+j*12,76,6,6,paper)):
      F?p('M0 24L38 0H366L394 19L318 24Z','#96846c')+rep(9,j=>g(48+j*28,3,1,l('M0 0L-21 16',deep,3)))+
        r(0,22,319,87,deep)+r(0,68,318,31,'#815333')+rep(20,j=>dot(7+16*j,73,2,sun)):
      r(0,13,394,96,deep,16)+r(7,15,309,6,sun)+r(0,67,316,32,fire)+rep(16,j=>g(8+j*19,79,1,p('M0-6L7 0L0 6L-7 0Z',sun)))+
        rep(3,j=>r(10+j*111,4,61,9,sun,4)+r(15+j*111,1,51,5,deep));
    return axles(21)+shell+windows+axles(0)+
      p('M316 16H386L398 75V108H316Z',ink)+p('M323 39H384L390 73H323Z',light)+
      rider(344,65,0)+p('M351 72L374 39H384L360 72Z',paper)+
      r(317,81,82,20,F?deep:color)+r(322,85,14,8,paper)+r(379,85,13,8,paper)+r(346,96,21,6,sun);
  }
  switch(kind){
    case 'liner':{
      const deck=r(-114,-49,230,18,paper)+r(-92,-60,185,11,paper)+
        rep(4,j=>g(-83+44*j,-57,1,r(-10,-49,20,50,sun)+r(-10,-57,20,14,ink)+r(4,-43,6,43,fire),B?-17:0))+
        rep(19,j=>r(-104+j*11,-45,8,7,deep)+r(-102+j*11,-44,4,4,sun))+
        rep(2,j=>g(-141+j*268,-38,1,r(-1,-81,3,85,paper)+r(1,-79,12,6,fire)))+
        l('M-174-39L-141-116L-99-47M87-48L127-116L172-42',paper,1);
      const hull=p('M-181-41H133L181-49L172 4H-142Z',ink)+
        p('M-154-7H174L172 4H-142Z',fire)+rep(26,j=>r(-148+j*12,-25,6,5,sun));
      if(F)return g(0,-13,.94,kit.skew(-166,25,-.16,g(166,0,1,deck+hull))+
        p('M-10-28L142-40L181-61L170-13L146 7L-10 15Z',deep)+l('M-10-23L142-35L180-55',sun,3)+kit.spot(12,-34,173,45));
      if(B)return deck+hull+tint(.7,p('M-181-41H65L-44 3H-142Z',screen))+p('M42-41L180-49L47-33Z',sun);
      return deck+hull+rep(17,j=>r(-113+14*j,-55,9,4,deep))+
        (G?l('M-141-115Q-9-67 127-115',sun,2)+rep(6,j=>r(-103+j*42,-32,23,4,light)):r(-178,-37,356,4,light));
    }
    case 'fan':case 'stopped':{
      const on=kind==='fan';
      if(E&&on)return kit.rotor(0,0,1.56);
      return (G?r(-22,-22,44,44,deep):dot(0,0,23,paper))+dot(0,0,20,ink)+
        rep(B?3:8,j=>g(0,0,1,p('M-2-2L-10-14L1-18L4-12L2-3Z',on?light:deep),j*(B?120:45)))+
        dot(0,0,5,on?sun:paper)+(F&&on?kit.spot(0,0,26,26,1):'');
    }
    case 'sky':{
      const id=data.id;
      const night=/^(h1-|h8-|h10-a|s3-a|s6-a|h6-b)/.test(id);
      const day=/^(s0-a|s2-[ab]|s4-a|s5-a|h5-[ac]|h6-[ad]|h7-[ab]|h10-c)/.test(id);
      if(B)return bg(night?ink:day?paper:deep)+
        p('M0 0H712L0 287Z',night?deep:day?light:ink)+
        tint(.4,p('M0 0H470L0 318Z',screen))+
        (day?dot(587,80,62,sun):'')+rep(7,j=>r(470,19+j*8,330,2,night?light:sun));
      if(E){
        if(day)return g(0,0,2,kit.sky());
        if(night)return bg(ink)+rep(10,j=>r(0,45+22*j,800,22,['#21204a','#333361','#413977','#554486','#665797'][j>>1]))+
          rep(75,j=>r(j*97%800,j*j*13%166,3,3,paper));
        return bg(deep)+rep(10,j=>r(j*80,14,78,220,ink)+r(j*80+7,27,64,200,'#393868')+r(j*80,14,78,5,light))+r(0,240,800,9,fire);
      }
      if(F){
        if(day||night)return bg(night?ink:'#5e797a')+kit.spot(655,88,512,252,night?1:0)+tint(.65,kit.spot(390,184,610,324,2));
        return kit.floor()+kit.wall(0,32,1,7)+kit.wall(371,218,-1,9)+kit.spot(383,140,225,164);
      }
      if(day)return bg('#81dfe8')+rep(6,j=>g(j*158,41+19*(j%3),2,r(0,0,55,4,paper)+r(9,-4,40,5,paper)+r(21,-10,17,7,paper)))+
        g(0,118,2.5,kit.forest(56));
      if(night)return bg(ink)+rep(9,j=>r(0,68+j*28,800,28,['#28225c','#423475','#56417f'][Math.floor(j/3)]))+
        rep(25,j=>g(j*137%800,j*j*43%157,1,r(-1,-5,2,10,paper)+r(-4,-1,8,2,sun)));
      return g(0,0,2.5,kit.base());
    }

    case 'badge':
      if(B)return p('M9 10L78 0L87 53L20 63Z',sun)+dot(48,32,27,paper)+tint(.4,p('M0 0H41L6 62Z',screen));
      if(F)return g(48,10,1,kit.block(0,24,44,44,26,'#d1b782',deep,'#785139'))+dot(48,29,23,paper);
      if(G)return kit.frame(14,0,68,64)+r(21,7,54,50,paper);
      return r(17,5,62,54,ink)+r(22,0,52,64,ink)+r(21,8,54,48,sun)+r(25,4,46,56,paper);
    case 'factory':
      if(F)return panel(0,0,900,180,kit.floor()+kit.wall(0,68,1,8)+kit.wall(424,280,-1,8)+kit.spot(421,217,380,188));
      if(G)return panel(0,0,900,180,g(0,0,2.5,kit.base()));
      if(E)return r(0,0,900,180,deep)+rep(15,j=>r(j*60,7,58,118,ink)+r(j*60,9,58,4,light)+r(j*60+7,27,42,87,deep))+r(0,128,900,5,sun);
      return r(0,0,900,180,paper)+p('M0 0H510L0 180Z',light)+p('M0 140L900 112V180H0Z',deep)+tint(.4,r(0,0,900,180,screen));
    case 'worker':return g(0,60,.73,portrait());
    case 'head':case 'profile':return portrait();
    case 'bust':{
      const head=E?r(-6,-11,12,13,paper)+r(-6,-12,12,4,ink):
        G?p('M-7 0V-10L-3-13L-1-10L5-13L7-9V0Z',sun)+r(-5,-6,10,7,paper):
        F?p('M-6-2L-7-10L0-13L7-8L5 0L0 3Z',sun)+p('M-6-8L0-13V3L-6-2Z',paper):
        p('M-6-8L-3-12H5L7-6L2 2L-4 0Z',paper)+p('M-7-7L-6-13H6V-9Z',ink);
      return p('M-10 10L-8 3L0 0L8 3L10 10Z',color)+head+r(-3,-5,1.5,2,ink)+r(2,-5,1.5,2,ink)+
        l(mood==='smile'?'M-2-2L0 0L2-2':mood==='worried'?'M-2 0L0-2L2 0':'M-2-1H2',ink,1);
    }
    case 'actor':case 'body':return figure();
    case 'vehicle':return vehicle();
    case 'town':return panel(0,0,640,180,street());
    case 'ice':case 'bus':
      return r(0,0,840,144,deep)+rep(2,j=>g(j?840:0,0,j?-1:1,
        (F?kit.wall(0,96,1,4):E?kit.tree(80,56)+kit.lamp(160):G?g(110,125,1.6,kit.tree(0,0)):dot(80,60,46,sun))+
        rep(6,k=>r(0,110+5*k,240,2,light))))+
        panel(176,0,488,144,artists[style]({...t,scene:kind,uid}));
    case 'pad':{
      const pad=panel(0,0,800,318,artists[style]({...t,scene:kind,uid,embedded:true,type:B?()=>'':type}));
      const capsule=g(567,85,1,dot(0,0,62,ink)+dot(0,0,59,paper)+
        p('M-51 31L-14-26H14L51 31L45 40H-45Z',ink)+
        p('M-42 26L-11-20H11L42 26Z',light)+r(-14,-32,28,8,deep)+
        l('M-28 15L-16 23H15L27 14M-18 25V32M18 25V32',ink,4)+r(-38,34,76,3,sun));
      return pad+capsule+g(0,288,1,r(0,0,218,30,ink)+type(109,21,'LC-34 · Cape Kennedy',15,paper));
    }
    case 'warehouse':{
      const image=artists[style]({...t,scene:kind,uid});
      return E||G?panel(0,0,607,318,image):r(0,0,607,318,ink)+panel(0,0,607,260,image)+
        type(304,298,'Wszyscy na zewnątrz!',23,paper);
    }
  }
}
