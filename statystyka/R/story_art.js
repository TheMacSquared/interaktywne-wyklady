// Wektorowe kadry statystyki. Współrzędne sceny 640, postać kotwiczona u stóp.
window.lcStory = (() => {
  const ink = '#213b4d';
  function paint(g, art, transform='') {
    g.insertAdjacentHTML('beforeend', '<g aria-hidden="true" pointer-events="none" transform="'+transform+'" stroke="'+ink+'" stroke-width="1.7" stroke-linecap="round" stroke-linejoin="round">'+art+'</g>');
  }
  function actor(g,x,y,size,role,flip=false,stride=0) {
    const woman = ['tea','lab','friend'].includes(role), cop=role==='patrol';
    const coat = {tea:'#89354c',lab:'#fffdf4',friend:'#47758b',patrol:'#34506a',phone:'#d99138'}[role] || '#507e92';
    const skin = role==='friend'?'#bd784e':'#f0b47c';
    paint(g,
      [-1,1].map(side=>'<g transform="rotate('+side*stride+' 0 -43) scale('+side+' 1)"><path fill="#394f63" d="M-1 -44H12L14 -4H5L0 -32Z"/><path fill="#fff3d9" d="'+(side===1?'M5 -5H14L21 -1V0H5Z':'M5 -5H14L15 0H-1Z')+'"/></g>').join('')+
      (woman?'<path fill="#583a34" d="M-12 -88Q-22 -63 -13 -57L3 -60L-1 -85Z"/><circle cx="-11" cy="-94" r="7" fill="#583a34"/>':'')+
      '<path fill="'+skin+'" d="M-6 -65V-78Q-16 -96 3 -97Q13 -97 13 -86L17 -81L13 -80Q13 -71 5 -73V-64Z"/>'+
      '<path fill="'+(woman?'#583a34':ink)+'" d="M-7 -76Q-22 -93 -6 -99Q7 -104 15 -94L13 -90L4 -93L0 -83L-4 -86Z"/>'+
      '<circle cx="8" cy="-85" r="1.45" stroke="none" fill="'+ink+'"/><path fill="none" d="M8 -77L12 -78"/>'+
      (role==='lab'?'<path fill="none" d="M-2 -86H3M3 -89H14V-84Q10 -78 4 -83Z"/>':'')+
      (cop?'<path fill="#304e68" d="M-13 -92L-16 -101L1 -106L15 -101L13 -94L21 -91Z"/><path stroke="#fff9df" d="M-12 -96H13"/><path fill="#efbe56" d="M2 -102H8L5 -97Z"/>':'')+
      '<path fill="'+coat+'" d="M-15 -41L-13 -62Q-12 -69 -6 -70L1 -63L6 -69Q13 -67 13 -55L15 -41Z"/>'+
      '<path fill="#fff9e6" d="M-9 -69L-6 -72L1 -63L-5 -60ZM1 -63L6 -70L9 -67L6 -60Z"/>'+
      (cop?'<path fill="#e1cf55" d="M-14 -57H13V-51H-14Z"/>':'')+
      (role==='phone'||role==='student'?'<rect x="-22" y="-66" width="12" height="27" rx="5" fill="#924c36"/><path fill="none" d="M-19 -62Q-8 -79 -6 -50"/>':'')+
      (role==='phone'?'<path fill="#34495a" d="M15 -63L11 -81L18 -83L22 -65Z"/><path fill="'+skin+'" d="M10 -60L8 -71Q10 -77 16 -72L18 -63Z"/><path fill="'+coat+'" d="M-13 -62Q-19 -46 -10 -45Q-1 -44 18 -61L9 -67L-5 -57L-4 -63"/>':
      '<path fill="'+skin+'" d="M7 -54Q15 -60 17 -54L16 -50L7 -48Z"/><path fill="'+coat+'" d="M-13 -64Q-20 -41 -10 -43L10 -48L8 -56L-5 -54L-4 -61"/>'+
      (role==='tea'?'<path d="M15 -55L22 -68"/><ellipse cx="23" cy="-70" rx="2.4" ry="4" transform="rotate(25 23 -70)" fill="#cbd7dc"/>':
       role==='weigh'?'':
       '<path fill="#ffefce" d="M15 -56L11 -67L22 -69L25 -56L17 -54Z"/><path stroke="#966451" d="M15 -64L20 -65M16 -61L21 -62"/>')),
      'translate('+x+' '+y+') scale('+(flip?-size:size)+' '+size+')');
  }
  function bust(g,x,y,s,fill,happy,index=0) {
    paint(g,'<path fill="'+fill+'" d="M-9 10Q-9 1 0 1T9 10Z"/><path fill="#fff8e4" stroke="none" d="M-3 3H3L0 7Z"/>'+
      '<rect x="-6" y="-10" width="12" height="13" rx="6" fill="'+(index%3?'#f0b780':'#cf8955')+'"/>'+
      '<path fill="'+ink+'" d="'+(index%2?'M-6 -4Q-9 -13 1 -11Q8 -11 6 -4L2 -8Z':'M-6 -4Q-10 -10 -5 -10Q0 -15 5 -10Q9 -8 6 -5L-2 -8Z')+'"/>'+
      '<path fill="none" stroke-width="1.2" d="M-2 -4v.4M2 -4v.4'+(happy==null?'':happy?'M-2 -1Q0 1 2 -1':'M-2 0Q0 -2 2 0')+'"/>',
      'translate('+x+' '+y+') scale('+s+')');
  }
  function town(g) {
    let a='<path fill="#b9dae4" d="M0 0H640V180H0Z"/><circle fill="#ffdb8d" cx="373" cy="40" r="26"/><path fill="#92b6bc" d="M0 70L130 39L270 81L455 49L640 82V180H0Z"/>';
    for(let i=0;i<9;i++){
      const h=65+i*19%46;
      a+='<g transform="translate('+i*72+' '+h+')"><path fill="'+['#f5d6a5','#c18869','#ffedc8'][i%3]+'" d="M0 0H72V110H0Z"/><path fill="#8d5543" d="M0 0L14 -14H58L72 0Z"/><path stroke="#567484" stroke-linecap="butt" stroke-width="10" stroke-dasharray="9 10" d="M12 16H65M12 38H65M12 60H65"/></g>';
    }
    paint(g,'<svg width="640" height="180"><g stroke="none">'+a+'<path fill="#678f82" d="M0 140Q35 75 78 136Q114 91 162 150H405Q437 99 488 143Q550 78 592 132Q617 91 640 130V174H0Z"/><path fill="#d2c2ac" d="M0 158H640V180H0Z"/></g></svg>');
  }
  function street(g) {
    town(g);
    paint(g,'<path fill="#edf6f1" fill-opacity=".72" d="M495 77H621V170H495Z"/><path fill="#3c5965" d="M484 77L496 68H622L632 77Z"/><path fill="#b7794b" d="M561 136H615V147H561Z"/><path d="M566 147V168M611 147V168M557 77V135"/><ellipse cx="540" cy="176" rx="26" ry="3" stroke="none" fill="#958b7e"/>');
    actor(g,540,177,.92,'student',true);
  }
  function patrol(g) {
    const q=document.createElementNS(g.namespaceURI,'g');
    q.setAttribute('transform','scale(1 .64)');g.appendChild(q);town(q);
    paint(g,'<path stroke="none" fill="#798894" d="M0 110H640V132H0Z"/><path stroke="white" stroke-dasharray="24 20" d="M0 124H640"/>'+
      '<path fill="#c05d41" d="M70 110V83L106 73L138 37H232L273 74L325 84L333 110Z"/><path fill="#dfefec" d="M122 73L144 44H181V73ZM190 44H229L260 73H190Z"/>'+
      '<path fill="#f3bf89" d="M208 72V63Q201 48 216 50L222 60L220 66L216 66V72Z"/><path fill="#263e50" d="M207 60Q199 46 217 49L221 54L212 54Z"/>'+
      '<path fill="#f4f3e7" d="M411 110V81L464 72L495 42H576L610 76V110Z"/><path fill="#537b95" d="M475 73L499 48H538V73ZM546 48H574L599 73H546ZM412 84H609V99H412Z"/><path fill="#3076af" d="M521 42V35H555V42Z"/><text x="511" y="96" fill="white" stroke="none" font-size="12" font-weight="bold">POLICJA</text>'+
      [122,279,459,575].map(x=>'<circle cx="'+x+'" cy="107" r="14" fill="#263747"/><circle cx="'+x+'" cy="107" r="7" fill="#c4d2d3"/>').join(''));
    actor(g,363,125,1.08,'patrol',true);
  }
  function room(g,y,h) {
    paint(g,'<g stroke="none"><path fill="#ede3cf" d="M0 0H640V160H0Z"/><path fill="#a2c6cb" d="M0 96H640V143H0Z"/><path fill="#c7bbab" d="M0 143H640V160H0Z"/><path fill="#94c2d4" d="M250 12H617V114H250Z"/><circle cx="559" cy="51" r="25" fill="#ffdc8a"/><path fill="#628b89" d="M250 88Q283 43 347 90T472 82T617 85V114H250Z"/><path stroke="#fff8e7" stroke-width="6" fill="none" d="M250 12H617V114H250ZM250 54H617M342 12V114M434 12V114M526 12V114"/><path stroke="#866149" stroke-width="6" d="M242 118H625"/><path fill="#59707a" d="M32 16H208V143H32Z"/><path fill="#a25e45" d="M38 22H202V143H38Z"/><path fill="#d2e6df" d="M49 32H115V89H49ZM125 32H191V89H125Z"/><path stroke="#f9ce79" stroke-width="4" d="M173 102H193"/></g>','translate(0 '+y+') scale(1 '+h/160+')');
  }
  function exam(g){
    room(g,0,146);
    actor(g,115,140,1.13,'friend');
    actor(g,201,146,1.29,'student');
    actor(g,555,146,1.32,'phone',true);
  }
  function tea(g,lady,opening){
    room(g,0,opening?180:115);
    paint(g,'<path stroke="none" fill="#eedec2" d="M0 0H225V100H0Z"/><path stroke="#b37c59" stroke-width="4" d="M104 0V100M109 0V100"/>');
    paint(g,'<path fill="#f6e5c4" d="M0 0H225V114H0Z"/><path fill="#936448" d="M0 70H640V113H0Z"/><path fill="#fff1d7" d="M0 70H640V104H0Z"/>','translate(0 '+(opening?66:0)+')');
    actor(g,45,opening?180:110,opening?1.64:1.04,lady?'tea':'student');
    paint(g,'<path fill="#936448" d="M0 0H640V34H0Z"/><path fill="#fff1d7" d="M0 0H640V24H0Z"/>','translate(0 '+(opening?145:79)+')');
    if(opening) paint(g,'<path fill="#fffdf5" d="M130 14H542Q554 14 554 26V56Q554 68 542 68H130Q118 68 118 56L85 49L118 41V26Q118 14 130 14Z"/><text x="336" y="46" text-anchor="middle" font-size="16" font-weight="bold" stroke="none" fill="#213b4d">Poznam, co nalano najpierw — mleko czy herbatę.</text>');
  }
  function lab(g){
    paint(g,'<path fill="#dcebe9" d="M104 39H600V255H104Z"/><path fill="#aacbd2" d="M117 53H262V202H117Z"/><path stroke="#fffaf0" stroke-width="5" d="M117 96H262M190 53V202"/><path fill="#7998a4" d="M104 218H600V255H104Z"/>');
    const portrait=document.createElementNS(g.namespaceURI,'svg');
    portrait.setAttribute('width',640);
    portrait.setAttribute('height',216);
    portrait.setAttribute('overflow','hidden');
    g.appendChild(portrait);
    actor(portrait,202,291,2.24,'lab');
    paint(g,'<path fill="#bcd3d5" d="M104 216H600V255H104Z"/><path fill="#fff7df" d="M104 216H600V225H104Z"/>'+
    [135,285,541].map((x,i)=>'<g transform="translate('+x+' 216)"><path fill="#f1faf9" d="M-6 -48H6V-30L20 -5Q21 0 16 0H-16Q-21 0 -20 -5L-6 -30Z"/><path stroke="none" fill="'+['#df9446','#6094ac','#b96259'][i]+'" d="M-9 -19H9L17 -4H-17Z"/><path d="M-8 -48H8"/></g>').join(''));
  }
  return {actor,bust,paint,town,street,patrol,room,exam,tea,lab};
})();
