const $=q=>document.querySelector(q);
const tools=toolsFor('F','kit','calm','lcShared');
$('#bank').innerHTML=tools.defs+isometric(tools).defs;
function addStrip(svg,course,num){
  const key=svg.match(/data-landscape="([^"]+)"/)[1];
  frames[key]={svg,href:links[course+'/'+num]};
}
for(const args of [['01','1.4'],['04','1.4'],['05','1.1'],...[2,3,5,6,7,8].map(i=>['09',i+'.1','ch'+i]),['10','1.2'],['11','Karta projektu','ch3']]){
  addStrip(statsPanorama(...args),'statystyka',args[0]);
}
for(const [num,title] of [['01','Łańcuch od'],['01','wózek przy rampie'],['03','Serpuchowie'],['03','alarm czujnika w dojrzewalni'],['04','wprost z obserwacji'],['04','z pomiaru i normy'],['05','Reguła zatrzymania'],['06','łożyska: wersja wyjściowa'],['06','raport o linie dźwigu'],['07','dwie oferty'],['08','dwa wentylatory, jeden staje']]){
  addStrip(riskOpening('R'+num,title),'analiza-ryzyka',num);
}
const ids=Object.keys(frames),select=$('select'),original=$('#original');
const names={A:'Oryginał',B:'Retro Scientific',E:'Pixel Art',F:'Izometria',G:'JRPG 16-bit'};
ids.forEach(id=>{
  const item=frames[id],temp=document.createElement('template');
  temp.innerHTML=item.svg;
  const svg=temp.content.querySelector('svg');
  item.group=svg.querySelector('[data-landscape]');
  item.title=svg.getAttribute('aria-label');
  item.view=svg.getAttribute('viewBox');
  const data=svg.querySelector('[data-figure-data]');
  if(data){
    data.removeAttribute('clip-path'); // Krawędzie kadru przycina karta galerii.
    item.overlay=data.outerHTML;
  }
  const [course,file]=item.href.split('/');
  const label=(id.startsWith('vista-')?'Winieta · ':'')+(course==='statystyka'?'Statystyka ':'Analiza ryzyka ')+file.slice(0,2);
  select.add(new Option(label+' · '+item.title.split('.')[0],id));
});
function show(id){
  if(!Object.hasOwn(frames,id))id=ids[0];
  select.value=id;
  const item=frames[id];
  const card=(s,svg)=>'<article><h2>'+s+' · '+names[s]+'<a href="'+item.href+'?grafika='+s+'">Wykład ↗</a></h2>'+svg+'</article>';
  $('#caption').textContent=item.title;
  $('output').textContent=(select.selectedIndex+1)+' / '+ids.length;
  original.innerHTML=card('A',item.svg);
  $('main').innerHTML=[...'BEFG'].map(s=>{
    const art='<g stroke="none" shape-rendering="'+('EG'.includes(s)?'crispEdges':'auto')+'">'+storyFrame(s,id,item.group)+'</g>';
    // Osobne identyfikatory masek dla każdego egzemplarza tej samej mapy.
    const data=(item.overlay||'').replaceAll('id="','id="'+s+'-').replaceAll('url(#','url(#'+s+'-');
    return card(s,'<svg role="img" aria-labelledby="caption" viewBox="'+item.view+'">'+art+data+'</svg>');
  }).join('');
}
function step(n){location.hash=ids[(select.selectedIndex+n+ids.length)%ids.length]}
select.onchange=()=>step(0);
$('input').onchange=e=>original.hidden=!e.target.checked;
document.querySelectorAll('button').forEach((btn,i)=>btn.onclick=()=>step(i?1:-1));
onkeydown=e=>{
  if(e.target!==select&&!e.altKey&&!e.ctrlKey&&!e.metaKey&&['ArrowRight','ArrowLeft'].includes(e.key))step(e.key==='ArrowRight'?1:-1);
};
onhashchange=()=>show(location.hash.slice(1));
onhashchange();
