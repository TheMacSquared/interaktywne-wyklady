// Każdy temat ma ten sam kadr 800 × 320. A pochodzi z bibliotek wykładów.
function compareArt(style, scene, mood, uid) {
  const D=style==='D';
  const [ink,paper,sky,water,deep,fire,sun,skin,shade,light,leaf]={
    A:'142842 fffdf3 d6edf0 609aa9 365475 c75b3b ffce88 f7b77f ce7853 adcbd8 398679',
    D:'233042 fff9e7 bfdfeb 64adbe 486e96 da5b42 fbc852 f6bd8b d78565 96c2d3 549474',
  }[D?"D":"A"].split(' ').map(x=>'#'+x);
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
  const draw=fn=>{const el=document.createElementNS('http://www.w3.org/2000/svg','g');fn(el);return el.innerHTML};
  function original(){
    if(scene==='face')return bg(sky)+[0,1,2].map(i=>lcStory.profile(145+i*260,152,i===2?-1.46:1.46,{bun:i===0,glasses:i===1,coat:[fire,deep,leaf][i],hair:[ '#492935',ink,'#763e2e'][i],mood:moods[i]})).join('');
    if(scene==='body')return bg(sky)+draw(el=>['student','phone','patrol'].forEach((role,i)=>lcStory.actor(el,155+i*245,292,2.6,role,i===2)));
    if(scene==='bus')return bg('#bfd1da')+g(-410,-71,2,draw(el=>lcStory.street(el,false))+g(252,117,.5,lcStory.bus('#356b93'))+rect(417,125,28,11,ink,2)+type(431,134,'A',10,sun)+rect(469,128,2,49,ink)+rect(460,116,20,18,'#356b93',2)+type(470,130,'A',13,paper)+l('M200 191H610',paper,2));
    if(scene==='pad'){
      const model=document.createElement('div');
      model.innerHTML='<div data-proto="P27"><div data-scene="kadry"></div></div>';
      const node=model.querySelector('[data-scene]');
      node.dataset.config=JSON.stringify({frames:[{svg:'<svg viewBox="0 0 800 318"><g class="f9p27-top"></g></svg>'}]});
      styleApollo(model,'B');
      return JSON.parse(node.dataset.config).frames[0].svg;
    }
    if(scene==='warehouse'){
      const model=document.createElement('div');
      model.innerHTML='<svg class="f9p-svg" viewBox="0 0 800 90"><g class="f9p1-top"></g></svg>';
      warehouseStory(model,'B');return model.innerHTML;
    }
    if(scene==='ice')return bg('#c6e4ea')+g(-360,59,1.8,statsPanorama('09','4.1','ch4').replace('<svg ','<svg width="840" height="144" '));
    return bg(sky)+'<g fill="none" stroke="#20394e" stroke-width="1.4">'+g(233,0,1.9,riskFactory().fan(0,''))+g(565,100,2.1,motifs.fan)+'</g>';
  }
  const screen='url(#'+uid+'dots)';

  const defs='<defs><pattern id="'+uid+'dots" width="5" height="5" patternUnits="userSpaceOnUse" patternTransform="rotate(22)">'+dot(2,2,1.25,ink)+'</pattern><pattern id="'+uid+'hatch" width="5" height="5" patternUnits="userSpaceOnUse" patternTransform="rotate(35)">'+rect(0,0,1,5,ink)+'</pattern></defs>';
  const tint=(a,b)=>'<g opacity="'+a+'" stroke="none">'+b+'</g>';
  function stage(){
    return bg('#f8ebce')+plain(rep(3,i=>rect(30+254*i,20,232,288,[sky,'#ffe0ab','#c6dfcc'][i],7)));
  }
  // Twarz w profilu, początek na wysokości kołnierza.
  function head(i,m,hat=false){
    const hair=['#51273a',ink,'#773939'][i],sad=m==='worried',talk=m==='speaking',joy=m==='smile';
    let b=i===0?dot(-38,-57,23,hair):'';
      b+=p('M-15-34L-13-7L-20 5L0 21L18 3L13-25Z',skin)+
        p('M-25-39Q-25-76 9-74Q32-72 35-50L34-37L44-23Q45-20 36-20L35-15L36-12L34-9Q35 1 28 1L12-2Q4-5 0-10',skin)+
        plain(p('M32-38L42-23L34-22ZM-11-19L11-3L13 5L-10-3Z',shade))+
        p(['M-9-22Q-39-22-35-56Q-30-90 9-81Q31-79 39-55Q13-57 4-38L2-22Z','M-16-14Q-41-55-23-73Q-4-89 16-78Q47-84 47-61Q34-48 9-57L4-30L-2-29L-5-15Z','M-12-14Q-48-50-22-74L-27-82L-8-78L-11-88L16-77Q39-80 42-54L30-60L31-50L18-59L5-39L0-20Z'][i],hair)+
        l('M-24-57Q-19-74 2-74M-18-52Q-16-64-4-67',i===1?deep:'#ac6050',1.8)+
        o(-3,-27,6.6,8,skin)+l('M-6-29q4-5 6 1l-3 3M32-22l-3 1',ink,1.1);
    b+=l(sad?'M19-43L32-39':talk?'M19-42Q25-48 33-43':'M19-40Q26-43 32-40',ink,2.6)+
      dot(29,-33,2.1,ink)+
      (talk?o(31,-12,4,5,ink):l(joy?'M22-14Q26-8 35-12':sad?'M22-9Q29-15 35-10':'M25-11H34',ink,2));
    if(i===1&&!hat)b+=l('M1-30L16-32M16-32a11 11 0 1 0 22 0a11 11 0 1 0-22 0',ink,2.6);
    if(hat)b+=p('M-39-48Q-37-85-7-85Q30-89 39-54L55-51V-45H-40Z',sun)+l('M-37-51H33M-8-81Q7-72 6-53',fire,4);
    return b;
  }
  function bust(i,m){
    const coat=[fire,deep,leaf][i];
    return (p('M-77 122Q-73 26-61 20L-18-1L19 4Q51 11 61 49L72 130Z',coat)+plain(p('M-74 115L-64 32L-46 65L-44 122ZM41 27L58 70L56 97L44 68Z',ink))+
      l('M-40 114L-44 53Q-48 18-61 25M27 67L51 62V88L32 92Z',ink,2)+rep(3,k=>dot(10+k*2,44+k*24,3,paper)))+
      head(i,m)+p('M-16-3L2 17L15 0L28 8L14 34L2 18L-12 37L-29 5Z',paper);
  }
  function people(){
    return stage()+rep(3,i=>g([118,410,675][i],[168,155,183][i],[1.68,-1.34,-1.72][i],bust(i,moods[i]),[-6,8,2][i]))+
      l('M262 0V320M538 0V320',paper,12)+l('M256 0V320M544 0V320',ink,2);
  }
  function person(i){
    const coat=[water,fire,deep][i],w=16;
    return (i<2?rect(-42,-167,38,86,i?deep:fire,13)+rect(-47,-130,20,45,sun,5):'')+
      p('M-21-115H23L26-8H6L0-82L-9-8H-30Z',ink)+
      p('M-30-10H-9L5 0H-32ZM6-10H26L40 0H6Z',paper)+
      p('M-31-98L-26-177L-14-193L12-191L25-163L31-94Z',coat)+
      g(0,-191,.69,head(i,i===1?'speaking':'calm'))+
      (i===2?p('M-28-229L-30-244L13-252L40-231Z',deep)+rect(-26,-234,66,6,ink)+rect(-26,-176,49,11,sun)+dot(13,-242,4,sun):'')+
      (i===1?rect(25,-224,13,39,ink,3):p('M17-113L10-159L51-164L57-119Z',paper)+l('M19-151L41-154M20-144L35-146',deep,2))+
      l(i===1?'M-13-158L-2-127L30-199':'M-15-160L-17-115L27-130',ink,w+4)+
      l(i===1?'M-13-158L-2-127L30-199':'M-15-160L-17-115L27-130',coat,w)+
      dot(i===1?31:30,i===1?-198:-132,i===1?7:10,skin);
  }
  function figures(){
    return skyArt()+rect(0,177,800,150,'#eedab5')+l('M0 216H800M0 270H800M244 177L121 320M572 177L724 320',shade,1.5)+
      rect(358,175,226,20,'#a75b3e',4)+rect(369,195,9,65,ink)+rect(568,195,9,65,ink)+
      g(142,293,1.05,person(0),-6)+g(668,303,-1.13,person(2))+
      g(430,171,1,p('M-25 7L-46-64Q-54-99-9-112Q31-91 35-8Z',fire)+g(-15,-109,.75,head(1,'speaking'))+
        p('M-25 4L12-25L75-5L102 74L81 79L57 21L-9 24Z',ink)+
        p('M81 79L103 74L126 89H84Z',paper)+rect(4,-133,14,42,ink,3)+
        l('M-24-76L8-33L14-105',ink,23)+l('M-24-76L8-33L14-105',fire,18)+dot(14,-109,10,skin));
  }
  function skyArt(night=false){
    if(night)return bg(ink);
    return bg(sky)+plain(rep(3,i=>g(i*305-32,32+39*(i%2),1,
      p('M0 31Q6 21 22 23Q34 7 52 16Q57-7 91 5Q126 0 128 23Q158 14 178 31Z',paper))));
  }
  function bus(){
    const wheel=x=>g(x,119,1,dot(0,0,24,ink)+dot(0,0,15,paper)+dot(0,0,10,light)+dot(0,0,5,deep)+
      (D?rep(6,i=>g(0,0,1,dot(0,12,1.3,ink),i*60)):''));
    const axles=[53,185,317];
    const panels=rep(3,i=>g(i*132,0,1,
      rect(8,24,90,44,deep,3)+rect(11,28,84,37,water,2)+
      rep(2,k=>g(31+k*44,65,.27,p('M-43 0L-28-37H24L46 0Z',ink)+dot(0,-60,26,skin)+p('M-21-42Q-45-100 10-89L31-74L3-70Z',ink)))+
      rect(50,25,5,43,ink)+tint(.44,p('M14 30H43L13 62ZM56 28H76L56 54Z',paper))+
      (i<2?rect(100,24,40,101,ink,3)+rep(2,j=>g(103+j*18,29,1,rect(0,0,16,87,light)+p('M0 65L16 44V83H0Z',deep)+rect(0,78,16,4,sun))):'')));
    return g(45,133,1,axles.map(x=>dot(x+27,116,22,ink)).join('')+
      rect(12,108,392,20,ink)+rect(58,0,134,18,deep,4)+rect(243,3,83,12,deep,3)+
      p('M0 116V22Q0 9 14 9H415Q429 9 432 29L446 88V117L433 126H10Z',sun)+
      p('M0 73H442V112H0Z',fire)+
      panels+
      p('M366 19H423L437 83H366Z',ink)+p('M370 40H423L431 77H370Z',water)+
      p('M399 76L420 40H424L410 76Z',light)+
      g(385,65,.27,head(1,'calm'))+p('M374 77V65H394L403 77Z',ink)+
      l('M368 32h-12v13',ink,4)+rect(352,42,7,14,ink,2)+
      rect(369,94,15,9,paper,3)+rect(423,94,15,9,paper,3)+rect(387,114,31,7,paper)+
      axles.map(wheel).join('')+type(396,36,'A',18,sun));
  }
  function street(){
    const houses=rep(7,i=>g(i*124-31,61+(i*27)%61,1,
      rect(0,0,124,188,[paper,light,sky][i%3])+rect(82,-24,14,31,fire)+
      p('M-4 0L24-22H97L128 0Z',D?fire:deep)+
      rep(12,j=>rect(10+(j%4)*29,14+Math.floor(j/4)*34,14,20, j%5===0?sun:deep))+
      (D?l('M0 7H124M0 45H124M0 79H124M0 113H124M4 3V166M120 3V166',ink,1.1)+rep(12,j=>l('M'+(17+j%4*29)+' '+(15+Math.floor(j/4)*34)+'v18',paper,1.5)):'')
    ));
    return skyArt()+plain(dot(525,74,47,sun))+
      houses+
      plain(rep(9,i=>o(i*105,207,82,45+i%3*12,leaf))+rect(0,228,800,92,paper)+rect(0,274,800,46,deep)+rep(7,i=>rect(i*128,298,80,5,paper)))+
      rect(527,146,5,126,ink)+rect(511,121,37,36,deep,4)+type(529,148,'A',25,paper)+
      tint(.88,rect(579,153,172,111,light))+p('M580 153H682L580 229Z',paper)+
      l('M580 264V152H750V264M661 152V226M680 263V231H737V263',ink,5)+
      rect(673,224,70,12,fire)+p('M563 154L575 139H750L765 154Z',ink)+
      g(619,269,-.34,person(0))+bus()+
      (D?l('M0 286H800M566 274L579 255M795 274L749 255M721 136V145M730 136V145',ink,1.4)+
        rep(3,i=>l('M'+(60+i*132)+' 211v8h12v-8',ink,1.1)):'')+
      '';
  }
  function sea(y){
    return plain(rect(0,y,800,320-y,water)+p('M0 '+(y+22)+'l174 8 241-10 173 17 212-22V320H0Z',deep)+
      rep(57,i=>rect(131*i%798,y+4+(i*i*11)%105,6+(i*17)%49,2,i%3?light:paper)));
  }
  function launch(){
    const x=250;
    const platform=rect(-138,222,210,13,ink)+rect(-120,235,26,19,ink)+rect(29,235,29,18,ink);
    const tower=rect(-113,38,47,181,water)+rep(6,i=>g(-112,39+30*i,1,l('M0 0L45 30V0L0 30H45',fire,4)+
      (D?l('M23 0V30M0 15H45',ink,1):'')))+
      l('M-113 220V39H-66V221',fire,6)+rect(-123,31,66,10,ink)+rect(-98,16,24,17,fire)+
      l('M-92 17V4M-68 44H-23V55',ink,3)+rep(3,i=>rect(-66,81+i*43,55,9,fire));
    const rocket=p('M-26 223L-18 205V119L-11 104V75L-3 59V32L0 10L4 33V59L12 75V104L19 119V205L27 223Z',paper)+
      plain(p('M1 61L11 75V104L18 120V205L24 222H5Z',light)+rect(-4,33,8,26,fire))+
      rect(-18,122,37,8,ink)+rect(-11,82,23,6,ink)+rect(-18,169,37,6,ink)+rep(3,i=>rect(-16+12*i,174,7,43,ink))+
      (D?l('M-17 140H17M-17 146H17M-15 203H17M-8 92H9',ink,1.4):'');
    const inset=g(570,101,1,dot(0,0,76,paper)+
      p('M-55 27L-14-35H14L55 27Q0 41-55 27Z',deep)+p('M-45 24L-10-28H10L45 24Z',light)+
      rect(-14,-42,28,8,fire)+p('M-55 27Q0 39 55 27V34Q0 48-55 34Z',ink)+
      l('M-27 4L-13 18H14L27 4M-15 18V29M14 18V29',ink,3)+rect(-10,-19,20,13,paper,3));
    return skyArt()+plain(dot(690,61,46,sun))+
      sea(191)+plain(p('M0 217L132 211L379 214L553 255L800 233V320H0Z',leaf)+p('M0 260L298 231L592 320H289L235 260L0 296Z',paper))+
      rect(42,199,62,20,deep)+p('M41 200Q71 163 103 200Z',paper)+
      (D?l('M0 216L140 201L327 210L383 186V223M112 218V156L118 150V219M380 186V154M306 232L372 208H407V222',ink,1.4)+rep(7,i=>rect(446+i*29,215,22,6,paper)):'')+
      g(x,0,1,platform+tower+rocket)+
      '<g stroke-dasharray="5 6">'+l('M'+(x+10)+' 80L415 101H504',ink,2.4)+'</g>'+inset+
      plain(rep(18,i=>g(i<8?13*i:510+i*16,325,.7+i%4*.32,p('M-30 0L-39-29L-13-15L-17-50L2-22L19-66L15-20L42-35L29 0Z',i%3?deep:ink))))+
      rect(0,282,254,38,ink)+type(127,307,'LC-34 · Cape Kennedy, Floryda',15,paper);
  }
  function flame(x,y,s){
    return g(x,y,s,p('M-44 0Q-67-18-43-78Q-43-51-26-49Q-42-94-1-137Q-5-94 24-75L34-102Q68-53 40 0Z',fire)+
      p('M-26 0Q-42-28-28-49L-12-27L0-85L23-36L34-59L26 0Z',sun)+
      p('M-12 0L-9-33L2-19L10-42L17 0Z',paper));
  }
  function warehouse(){
    const smoke=rep(20,i=>dot((93*i)%330,(i*17)%134,40+11*(i%4),i%3?deep:'#44314b'));
    const hall=p('M-5 245V150L170 101L358 153V258Z',light)+p('M-8 162L170 110L365 161L365 143L170 88L-8 143Z',ink)+
      rect(0,162,352,10,fire)+rect(0,249,356,11,ink)+
      rep(3,i=>g(19+i*111,175,1,rect(0,0,89,75,ink)+rect(2,1,85,23,deep)+l('M4 10H85M4 17H85',ink,2)+flame(27,74,.44)+flame(60,74,.35)));
    const worker=g(516,200,-1.03,
      p('M-84 123L-68 58Q-62 7-21 1L12 6L68 0L141-23L148 5L71 32L49 48L54 124Z',deep)+
      p('M140-20L163-30L194-34Q201-29 170-22L175-11L159-5L146 0Z',skin)+
      p('M-53 125L-41 4L-19 1L2 34L22 4L41 6L53 125Z',sun)+
      l('M-29 15L-19 78M31 11L26 73M-44 78H46M-47 99H47',paper,9)+head(2,'speaking',true)+
      l('M-51 44L-37 63L9 16',deep,31)+p('M-4 9L11-20L15-16L13-6L35-1L32 5L16 6L11 21Z',skin));
    return bg(ink)+plain(smoke)+
      rep(6,i=>flame(25+56*i,162,.64+(i%3)*.22))+
      plain(rect(0,240,800,80,deep)+rep(3,i=>p('M'+(18+i*112)+' 251l89 0 48 69H'+(i*96)+'Z',i%2?fire:shade)))+
      hall+
      (D?rep(8,i=>l('M0 '+(180+i*9)+'h18m91 0h19m92 0h21m89 0h20',ink,1.2))+l('M0 151L170 101L358 153M0 157L170 107L358 159',paper,2):'')+
      worker+rect(608,0,192,320,paper)+
      p('M352 12H565Q587 12 587 34V72Q587 92 564 92H471L446 126L450 92H352Q331 92 331 70V34Q331 12 352 12Z',paper)+
      type(458,46,'Pożar!',26,fire)+type(458,73,'Wszyscy na zewnątrz!',18)+
      type(703,69,'PROTOKÓŁ NR 1',15)+type(703,95,'godz. 03:40',16)+l('M628 115H780',deep)+type(703,151,'Hala spłonęła',19,fire)+
      rep(4,i=>rect(631,176+18*i,i===3?81:144,2,light));
  }
  function bird(i){
    const bill=i===2?fire:ink;
    return p('M-25 0L-17-13L1-7L10-13L34 0Z',sun)+
      p('M-34-10Q-44-48-23-90Q-19-139 12-132Q39-128 24-87Q52-25 18-10Z',ink)+
      p('M19-92Q-10-79-9-10H16Q48-32 19-92Z',paper)+
      p('M-11-87Q-46-73-53-28Q-20-36-11-87Z',deep)+
      (i===1?p('M-6-105Q14-122 26-107L23-83L-5-87Z',paper)+l('M-4-91L20-83',ink,3):i===2?l('M-15-111L-1-122L10-119',paper,7):'')+
      p('M24-108L57-98L23-95Z',bill)+plain(dot(13,-108,5,paper)+dot(14,-108,2.7,ink));
  }
  function ice(){
    return skyArt()+plain(dot(647,78,60,sun))+
      (rep(4,i=>g(i*227-49,34+(i%2)*37,1,p('M-95 181L141 0L340 181Z',i%2?water:light)+
        p('M34 82L141 0L234 85L145 43L105 75L113 47Z',paper)+p('M141 0L234 85L312 176L216 115Z',deep))))+
      sea(179)+p('M37 307L157 222L389 210L654 224L796 298L724 330H68Z',light)+p('M37 307L157 222L389 210L654 224L796 298L522 286L431 316L244 290Z',paper)+
      rep(3,i=>g(220+i*174,259-(i%2)*17,[1,1.13,1.39][i],o(2,0,57,6,light)+bird(i),0));
  }
  function fan(){
    function unit(icon){
      return rect(-117,-117,234,234,icon?paper:light,12)+
        dot(0,0,102,ink)+dot(0,0,94,icon?paper:deep)+
        rep(3,i=>g(0,0,1,p('M-4 12C-20-24-69-53-29-79Q32-110 25-62L6 10Z',icon?water:paper),i*120))+
        (icon?'':rep(4,i=>g(0,0,1,dot(-99,-99,7,ink)+l('M-102-102L-96-96',paper,1.5)+l('M15 0H99',ink,4),i*90))+
        (D?rep(4,i=>'<circle r="'+(28+17*i)+'" fill="none" stroke="'+ink+'" stroke-width="2"/>'):''))+
        dot(0,0,19,ink)+dot(0,0,12,sun);
    }
    const backdrop=bg('#dcebe6')+rep(10,i=>l('M'+i*46+' 0v320','#9bb9ba',1.5))+rect(456,0,344,320,paper);
    return backdrop+g(230,160,1,unit(false))+g(614,160,.57,rect(-124,-124,248,248,ink,13)+unit(true));
  }
  const tools={uid,scene,moods,g,p,rect,rep,dot,type,l,screen,bg,tint,o};
  const comic={face:people,body:figures,bus:street,pad:launch,warehouse,ice,fan};
  const body=({A:original,B:posters,C:editorial,D:comic[scene],E:arcade,F:isometric,G:jrpg})[style](tools);
  return '<svg viewBox="0 0 800 320" xmlns="http://www.w3.org/2000/svg" width="800" height="320">'+defs+
    '<g stroke="'+(D?ink:'none')+'" stroke-width="2.1" stroke-linejoin="round">'+body+'</g></svg>';
}
