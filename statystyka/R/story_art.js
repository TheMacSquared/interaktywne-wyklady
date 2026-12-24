// Portret w układzie rs_profile (shared/lc_story.R), początek przy kołnierzu.
// Małe sylwetki kotwiczymy u stóp. Grupy dekoracyjne nie przechwytują kliknięć.
window.lcStory = (() => {
  const ink = '#142842', paper = '#fff9e6', gold = '#ffbd55';
  const path = (d,fill) => '<path d="'+d+'" fill="'+fill+'"/>';
  const line = (d,c,w=2) => '<path d="'+d+'" fill="none" stroke="'+c+'" stroke-width="'+w+'" stroke-linecap="round"/>';
  const box = (x,y,w,h,c,r=0) => '<rect x="'+x+'" y="'+y+'" width="'+w+'" height="'+h+'" rx="'+r+'" fill="'+c+'"/>';
  const dot = (x,y,r,c) => '<circle cx="'+x+'" cy="'+y+'" r="'+r+'" fill="'+c+'"/>';
  const at = (x,y,s,art) => '<g stroke="none" transform="translate('+x+' '+y+') scale('+s+' '+Math.abs(s)+')">'+art+'</g>';
  const slot=(kind,body,options={})=>'<g data-art-slot="'+kind+'" data-person="'+(options.bun?0:options.glasses?1:2)+
    '" data-coat="'+(options.coat||'')+'" data-mood="'+(options.mood||'calm')+'" data-role="'+(options.role||'')+'"><g>'+body+'</g></g>';
  function paint(g,art,transform=''){
    g.insertAdjacentHTML('beforeend','<g aria-hidden="true" pointer-events="none" transform="'+transform+'" stroke="none">'+art+'</g>');
  }
  const expressions = {
    calm:['M20-38Q27-40 34-38M30-29V-27','M35-9L25-8'],
    speaking:['M20-37Q27-39 34-42M30-29V-26',null],
    reading:['M19-38Q27-40 34-36M28-25L33-23','M35-9L25-8'],
    focused:['M20-38L34-37M30-28V-26','M35-9L25-8'],
    worried:['M20-35Q26-36 34-43M30-29V-27','M22-6Q29-13 36-9'],
    listening:['M20-38Q25-43 34-40M31-29V-26','M35-9L25-8'],
    smile:['M33-38Q26-42 21-37M30-29V-27','M19-15Q25-5 36-10'],
    pleased:['M20-39Q28-43 34-38M25-27Q29-32 34-27','M19-15Q25-5 36-10']
  };
  function expression(mood){
    const [eye,mouth]=expressions[mood];
    return line(eye,ink,3.8)+(mouth?line(mouth,'#773942',3):path('M36-13Q25-16 21-10Q28-4 36-6Z','#612f33'));
  }
  function head({skin='#f7b77f',hair=ink,bun=false,glasses=false,mood='calm',hat}={}){
    const hats={
      patrol:path('M-34-62Q-54-94 15-91L50-80L40-58Z','#325478')+path('M-29-64L43-69L62-56L-24-53Z',ink)+dot(23,-73,6,gold),
      straw:path('M-60-52L-34-63L-24-89H29L38-63L65-52Z','#ffcf78')+box(-34,-70,72,10,'#963e31'),
      hard:path('M-39-56Q-36-93 2-93Q37-93 42-60L57-52H-40Z',gold)+box(-37,-60,80,7,'#de792e')+box(-10,-94,14,30,'#ffde81',5)
    };
    return slot('head',(bun?dot(-34,-42,24,hair)+path('M-38-37Q-38-12-19-7L-10-47Z',hair):'')+
      path('M-16-24H15V2L-1 18L-16 2Z','#ce7853')+
      path('M33-55Q41-39 38-31L48-18L37-15L36 0Q12 6-8-8L-20-32L-19-55Z',skin)+
      path('M-14-12Q-39-29-28-60Q-21-85 12-77Q42-77 43-55Q31-46 6-54L-6-31L-8-14Z',hair)+
      path('M-22-61Q-8-82 24-67Q-4-70-22-50Z','rgba(255,255,255,.16)')+
      dot(-7,-26,7,skin)+line('M-10-25q2-6 6-1','#ce7853')+
      (Array.isArray(mood)?mood.map((m,i)=>'<g class="court-mood mood-'+(i+1)+'">'+expression(m)+'</g>').join(''):expression(mood))+
      (glasses?line('M-4-30L22-28M39-29H42M20-27a10 10 0 1 0 20 0a10 10 0 1 0-20 0',ink,2.7):''),{mood,bun,glasses})+(hats[hat]||'');
  }
  function profile(x,y,s,options={}){
    const {coat='#426989',shade='#203653'}=options;
    return at(x,y,s,slot("profile",path('M-70 123L-62 48Q-60 12-24 2L17 4Q45 13 47 49L53 123Z',coat)+
      path('M-70 123L-62 48Q-60 16-33 9L-43 52Q-27 79-32 123ZM15 6L23 45L44 83L52 123H30L-2 48Z',shade)+
      head(options)+path('M-18 0L-1 18L16 2L25 12L13 34L-1 20L-12 35L-30 9Z',paper),options));
  }
  const cast={
    friend:{coat:'#b74d39',shade:'#772f39',hair:'#492935',skin:'#e49b69',bun:true,mood:'smile'},
    student:{coat:'#39798a',shade:'#204855',hair:'#763e2e',mood:'listening'},
    phone:{coat:'#d98c37',shade:'#924635',mood:'speaking'},
    patrol:{coat:'#375780',hat:'patrol',mood:'focused'},
    weigh:{coat:'#4e8391',mood:'calm'},
    survey:{coat:'#337f76',glasses:true,mood:'listening'}
  };
  function actor(g,x,y,size,role,flip=false,stride=0,mood){
    const person={...cast[role]};
    if(mood)person.mood=mood;
    const {coat,skin='#f7b77f'}=person;
    const legs=[-1,1].map(side=>'<g transform="rotate('+side*stride+' 0 -43) scale('+side+' 1)">'+
      path('M-1-44H12L14-4H5L0-32Z',side===1?'#355473':ink)+path('M5-5H14L21-1V0H5Z',ink)+'</g>').join('');
    const hand=role==='phone'?path('M10-61L11-81L17-82L19-62Z',ink)+path('M10-60L8-71Q10-77 16-72L18-63Z',skin)+
      path('M-14-62Q-19-46-10-45Q-1-44 18-61L9-67L-5-57L-4-63Z',coat):
      role==='weigh'?box(-14,-60,8,21,coat,4)+dot(-10,-39,3,skin):
      path('M10-47L7-64L22-67L26-50Z',role==='survey'?gold:paper)+line('M11-60L19-62M12-56L20-58','#8c7256',1.4)+
      dot(12,-52,4,skin)+path('M-14-65Q-23-40-7-43L11-48L7-56L-7-53L-5-63Z',coat);
    paint(g,at(x,y,flip?-size:size,slot("actor",legs+
      (role==='student'||role==='phone'?box(-22,-67,13,28,'#763c31',5)+box(-22,-53,8,11,'#bd6340',3):'')+
      profile(0,-77,.27,person)+(role==='patrol'?box(-14,-61,26,6,'#e2dd70'):'')+hand,{...person,role})));
  }
  function bust(g,x,y,s,fill,happy,index=0) {
    paint(g,slot('bust','<path fill="'+fill+'" d="M-9 10Q-9 1 0 1T9 10Z"/><path fill="#fff8e4" stroke="none" d="M-3 3H3L0 7Z"/>'+
      '<rect x="-6" y="-10" width="12" height="13" rx="6" fill="'+(index%3?'#f0b780':'#cf8955')+'"/>'+
      '<path fill="'+ink+'" d="'+(index%2?'M-6 -4Q-9 -13 1 -11Q8 -11 6 -4L2 -8Z':'M-6 -4Q-10 -10 -5 -10Q0 -15 5 -10Q9 -8 6 -5L-2 -8Z')+'"/>'+
      '<path fill="none" stroke="#142842" stroke-width="1.2" d="M-2 -4v.4M2 -4v.4'+(happy==null?'':happy?'M-2 -1Q0 1 2 -1':'M-2 0Q0 -2 2 0')+'"/>',{coat:fill,mood:happy==null?'calm':happy?'smile':'worried'}),
      'translate('+x+' '+y+') scale('+s+')');
  }
  function town(g) {
    const skyline=Array.from({length:10},(_,i)=>at(i*68,59+(i*19)%49,1,
      box(0,0,68,124,['#f5d6a5','#c67654','#ffedc8'][i%3])+path('M-3 0L13-16H58L71 0Z','#365475')+
      box(50,-23,8,17,'#904337')+box(51,0,17,110,'rgba(87,45,38,.16)')+
      [11,33,55,77].map(y=>line('M9 '+y+'h50','#476579',7).replace('stroke-linecap="round"','stroke-dasharray="10 9"')).join(''))).join('');
    paint(g,slot('town','<svg width="640" height="180" overflow="hidden">'+box(0,0,640,180,'#c7e7ec')+dot(387,43,32,'#ffcd83')+
      path('M0 65Q61 17 141 66T331 53T640 73V160H0Z','#82aeb0')+
      path('M234 39Q254 21 268 27Q287 2 319 26Q343 19 353 39Z',paper)+skyline+
      path('M0 144Q22 103 58 128Q91 76 129 140Q164 116 198 157H411Q440 80 497 124Q547 68 612 135L640 126V175H0Z','#396e68')+
      box(0,158,640,22,'#d7c19a')+path('M0 171L309 159L487 180H0Z','#af987d')+'</svg>'));
  }
  function street(g,late) {
    town(g);
    paint(g,box(495,77,126,93,'rgba(232,249,245,.74)')+path('M484 77L496 65H622L632 77Z',ink)+
      line('M495 77V170M621 77V170M566 147V168M611 147V168M557 77V135',ink,4)+box(561,136,54,11,'#b7794b')+
      path('M498 83H551L498 133Z',paper), 'translate(520 175) scale(.48) translate(-530 -170)');
    actor(g,520,177,.46,'student',true,0,late?'worried':'calm');
  }
  function patrol(g) {
    const q=document.createElementNS(g.namespaceURI,'g');
    q.setAttribute('transform','scale(1 .64)');g.appendChild(q);town(q);
    paint(g,box(0,104,640,29,'#536675')+line('M0 126H640',paper,3).replace('<path','<path stroke-dasharray="35 19"')+
      path('M40 104V77L83 67L126 30H220L265 67L311 74Q333 80 333 97V110H42Z','#bd4e37')+
      path('M40 92H333V110H42Z','#823b36')+path('M99 68L133 37H172V68ZM182 37H217L254 68H182Z','#bfe3e9')+
      at(210,62,.29,head({hair:'#542d38',mood:'worried'}))+path('M193 68Q209 52 224 68Z','#335e7c')+
      box(311,81,20,8,paper,3)+box(44,79,10,10,'#ffb063')+line('M176 72V100M191 76H205','#85352b',3)+
      path('M420 110V81L464 72L495 42H576L610 76V110Z',paper)+
      path('M475 73L499 48H538V73ZM546 48H574L599 73H546ZM420 84H610V101H420Z','#365475')+
      box(521,34,34,8,'#287ec0',2)+box(420,80,23,5,gold)+
      '<text x="511" y="97" fill="white" font-size="12" font-weight="bold">POLICJA</text>'+
      [104,277,459,575].map(x=>dot(x,106,16,ink)+dot(x,106,8,'#b3c9cc')+dot(x,106,4,'#537595')).join(''));
    actor(g,378,126,1.1,'patrol',true);
  }
  function room(g,y,h) {
    paint(g,box(0,0,640,160,'#f1cd98')+box(0,88,640,52,'#407880')+box(0,140,640,20,'#b18463')+
      path('M0 0H224V140L145 160H0Z','#28495f')+box(36,10,168,130,'#975239')+
      box(48,24,144,61,'#bfdfde')+line('M120 24V85','#975239',8)+box(170,97,23,5,gold)+
      box(250,0,367,114,'#b4dce4')+dot(467,43,34,'#ffd484')+
      path('M250 93Q296 32 352 72T472 82T617 62V114H250Z','#719d95')+
      path('M250 92L314 92L347 67L390 92H509L539 64L581 92H617V114H250Z','#345663')+
      line('M250 0V114H617V0M250 54H617M342 0V114M434 0V114M526 0V114',paper,6)+
      box(239,116,388,7,'#8e4a35')+path('M255 123H612L531 160H171Z','rgba(255,231,173,.34)'),
      'translate(0 '+y+') scale(1 '+h/160+')');
  }
  function exam(g){
    room(g,0,146);
    paint(g,'<svg width="640" height="146" overflow="hidden">'+profile(63,85,.99,cast.friend)+profile(182,80,-.98,cast.student)+profile(568,84,-1,cast.phone)+
      at(568,84,-1,box(-14,-34,18,53,ink,4)+path('M-15 17L-23-14Q-19-32-7-21L-1-6L-1 17Z','#f7b77f')+
      path('M-59 80Q-63 25-35 22L-18 4L4 13L-13 68Z','#cb7333'))+'</svg>');
  }
  function tea(g,lady,opening){
    const base=opening?144:78;
    paint(g,'<svg width="640" height="'+(base+34)+'" overflow="hidden">'+box(0,0,640,base,'#284956')+box(150,0,340,base,'#92bfc7')+
      path('M150 76Q216-4 309 54T490 44V145H150Z','#5a8781')+
      line('M235 0V144M320 0V144M405 0V144M150 37H490',paper,6)+
      path('M77 0H193Q168 79 113 115L158 152H71ZM459 0H566V150H480L517 98Q476 77 459 0Z','#963e3b')+
      profile(39,base*.55,opening ? .84 : .53,lady?{coat:'#953c49',shade:'#59283c',bun:true,hair:'#552932',mood:opening?'smile':'focused'}:{mood:'reading'})+
      (opening?profile(599,83,-.88,{glasses:true,hair:'#63382e',mood:'listening'})+
        path('M118 14H518Q528 14 528 24V57Q528 67 518 67H120L87 77L108 54V24Q108 14 118 14Z',paper)+
        '<text x="318" y="46" text-anchor="middle" font-size="16" font-weight="bold" fill="#213b4d">Poznam, co nalano najpierw — mleko czy herbatę.</text>':'')+
      box(0,base-10,640,44,'#884837')+box(0,base-10,640,32,'#f6d79e')+box(0,base+12,640,4,paper)+'</svg>');
  }
  function lab(g){
    paint(g,box(104,39,496,216,'#255669',9)+box(114,47,146,157,'#9ccdd3')+
      path('M114 151L209 47H253L114 202Z','#daeef0')+line('M114 96H260M190 47V202',paper,5)+
      profile(201,126,1,{coat:'#fffdf3',shade:'#90b4c1',hair:'#492935',glasses:true,bun:true,mood:'focused'})+
      path('M146 166Q162 144 174 169L191 190L231 166L244 188L205 219H155Z','#bdd9de')+
      box(104,216,496,39,'#52778b')+box(104,216,496,11,'#e0efe8')+
      [130,247,541].map((x,i)=>at(x,i===1?184:216,.94,path('M-6-48H6V-30L20-5Q21 0 16 0H-16Q-21 0-20-5L-6-30Z','#e7f6f7')+
      path('M-9-19H9L17-4H-17Z',['#df9446','#42a5a9','#b96259'][i])+box(-9,-50,18,5,'#91bfca'))).join('')+
      path('M227 169Q237 156 245 165L242 172Q258 180 234 186Z','#f7b77f'));
  }
  // Wspólny autobus do animacji i panoramy. Koła dotykają jezdni na y=126.
  function bus(stripe='#b43d32'){
    const axles=[44,163,282];
    // Dalszy rząd widać tylko poniżej podwozia, w stronę czoła autobusu.
    const farWheel=x=>at(x+25,102,.96,dot(0,0,21,'#101f32')+dot(0,0,13,'#445c70'));
    const wheel=x=>at(x,105,1,dot(0,0,21,'#101f32')+dot(0,0,13,'#76909c')+
      dot(1,1,10,'#c7dadb')+dot(0,0,5,'#40586a')+line('M-8 0h.1M8 0h.1M0-8v.1M0 8v.1',ink,2.6));
    const door=x=>at(x,23,1,box(0,0,40,85,ink,3)+[3,21].map(u=>
      box(u,4,16,75,'#416478',2)+box(u,4,16,37,'#89b9c6',2)+
      path('M'+u+' 29l16-22v12l-16 22Z','#bfdee1')+box(u,69,16,3,'#ecad49')).join(''));
    const riders=[25,65,143,182,261,300].map((x,i)=>profile(x,55,.21,
      {coat:['#ad4f40','#305570','#43817a'][i%3],bun:i%3===0,glasses:i%2===0,hair:i%2?ink:'#644338'})).join('');
    return slot("vehicle",axles.map(farWheel).join('')+box(8,108,376,6,'#24394d',3)+
      path('M64 12L77 2H157L172 12H210L218 6H286L293 12Z','#587382')+
      line('M85 7H146','#b3cccf',3)+
      path('M0 104V26Q0 12 14 12H375Q390 12 393 32L400 77V100Q400 112 388 112H9Z','#ffc34e')+
      path('M0 21H328V69H0Z',ink)+box(6,27,309,36,'#81b4c1',2)+
      riders+box(0,63,321,7,ink)+box(0,70,321,36,'#ffc34e')+
      path('M7 27H55L25 63H7ZM74 63L104 27H120L90 63ZM160 63L190 27H224L194 63ZM204 63L234 27H241L211 63Z','rgba(236,251,249,.4)')+
      [44,162,280].map(x=>box(x,24,4,42,ink)).join('')+
      box(0,74,330,25,stripe)+box(0,102,330,7,'#db8733')+
      box(0,85,6,16,'#a7302e',2)+box(0,89,6,4,paper)+
      line('M9 81H18M9 86H18M9 91H18',ink,2)+
      axles.map(x=>path('M'+(x-25)+' 110v-5a25 25 0 0 1 50 0v5Z','#314558')+wheel(x)).join('')+
      door(83)+door(202)+
      path('M324 20H378Q388 20 390 34L398 75Q399 81 390 81H324Z',ink)+
      path('M330 38H386L392 73H330Z','#719dae')+
      profile(347,62,.24,{coat:'#294d70',mood:'focused'})+
      path('M330 38H350L330 64ZM359 72L381 38H386L388 48L371 72Z','#b0d7df')+
      box(324,73,71,8,ink)+line('M336 72l19-9M365 72l19-9',ink,2)+
      box(338,26,38,5,'#ffb74b',1)+
      path('M324 84H400V100L389 106H334L324 99Z',stripe)+
      path('M326 86L342 89L347 97H329ZM398 86L384 89L379 97H395Z',paper)+
      box(348,88,30,4,ink,2)+box(352,101,21,6,paper,1)+
      line('M326 30L313 34V44M390 31L403 35V42',ink,3)+box(308,38,8,13,ink,3)+box(400,38,7,13,ink,3),{coat:stripe});
  }
  return {bus,actor,bust,paint,town,street,patrol,room,exam,tea,lab,profile,head,at};
})();
