names.push('D · Margines','E · Scena','F · Powiązania','A+B · Minimum');
notes.push(
 ['Margines','Gdy prowadzący często wraca do wcześniejszych etapów.','Pionowy spis treści zwalnia wysokość. Objaśnienie i wzór czyta się jak fragment podręcznika.','Spis zabiera szerokość tabelom. Na telefonie wraca nad treść.'],
 ['Scena','Pokaz w przyciemnionej sali, jeden główny wykres.','Jasna kreska i bursztynowy wynik skupiają wzrok. W ciemnym polu widać, co zmienia się w danych.','Na jasnym rzutniku giną półtony. Duży ciemny panel mocno odcina się od strony.'],
 ['Powiązania','Gdy student ma prześledzić drogę od wiersza do znaku na wykresie.','Kliknij wiersz lub znak. Tabela i wykres wskazują tę samą osobę. Sterowanie jest pod wynikiem.','Dwa widoki dzielą przestrzeń. Przy szerokich danych trzeba ograniczyć liczbę kolumn.'],
 ['Minimum','Punkt wyjścia dla obu kursów. Wypróbuj zmianę kroku, stylu przycisków i wykresu.','Kreska pokazuje etap, spokojny nagłówek porządkuje tabelę. Kolor zostaje dla danych i aktywnego wyboru.','Cienkie linie na słabym rzutniku mogą zanikać. Wtedy przydaje się pełny akcent na głównej akcji.']);
let picked=5;
const times=data.map(r=>r[3]),avg=times.reduce((a,b)=>a+b)/times.length;
const fmt=z=>z.toLocaleString('pl-PL',{maximumFractionDigits:2});
function formula(){
 const cards=['Średnia arytmetyczna czasu dojazdu','x̄ oznacza średni czas dojazdu w tej grupie.','Dodajemy czasy dojazdu. 17 + 21 + 39 + 5 + 34 + 91 = 207 min.','Dzielimy przez liczbę osób. Każda z sześciu osób ma tę samą wagę.','Wszystkie części razem · x̄ = 207 min / 6 = 34,5 min'];
 return '<section class="lc-fs" data-n="3" aria-label="Średnia arytmetyczna"><div class="lc-fs-tex" aria-label="Średnia równa sumie czasów podzielonej przez liczbę osób"><span class="lc-fs-p1">x̄</span> = <span class="frac"><span class="lc-fs-p2"><span class="sigma"><sup>n</sup>∑<sub>i = 1</sub></span> xᵢ</span><span class="lc-fs-p3">n</span></span></div><div class="lc-fs-track" tabindex="0" aria-label="Objaśnienia wzoru">'+cards.map(t=>'<div class="lc-fs-card">'+t+'</div>').join('')+'</div><div class="lc-fs-nav"><button class="lc-fs-go" data-lc-fs-go="-1" aria-label="Poprzednia część wzoru">‹</button><div class="lc-fs-dots">'+cards.map((t,i)=>'<button class="lc-fs-dot" data-lc-fs-dot="'+i+'" aria-label="'+t+'"></button>').join('')+'</div><button class="lc-fs-go" data-lc-fs-go="1" aria-label="Następna część wzoru">›</button></div></section>';
}
function plot(type=$('graph').selectedIndex,stage=k,person=picked){
 const strip=type===2;
 const X=z=>55+4.1*z;
 let g='<svg class="plot" viewBox="0 0 490 '+(strip?158:248)+'" role="group" aria-label="Czas dojazdu w minutach">';
 const end=strip?110:202;
 for(let a=0;a<=100;a+=20)g+='<path stroke="var(--grid)" d="M'+X(a)+' 32V'+end+'"/><text fill="currentColor" text-anchor="middle" x="'+X(a)+'" y="'+(end+19)+'">'+a+'</text>';
 g+='<text x="260" y="'+(end+40)+'" text-anchor="middle" fill="currentColor">Czas dojazdu (min)</text>';
 if(stage===2)g+='<path stroke="var(--mark)" stroke-dasharray="4 3" stroke-width="1.6" d="M'+X(avg)+' 25V'+end+'"/><text x="'+X(avg)+'" y="18" fill="var(--mark)" text-anchor="middle">średnia '+fmt(avg)+'</text>';
 times.forEach((z,i)=>{
  const y=strip?(i%2?87:49):45+i*29,mark=i===person?'var(--mark)':'var(--blue)';
  g+='<g data-pick="'+i+'" tabindex="0" role="button" aria-pressed="'+(i===person)+'" aria-label="Osoba '+(i+1)+', '+z+' minut" fill="'+mark+'">';
  if(!strip)g+='<text x="12" y="'+(y+5)+'">#'+(i+1)+'</text><rect x="48" y="'+(y-13)+'" width="428" height="27" fill="transparent"/>';
  if(type===1)g+='<rect x="55" y="'+(y-6)+'" width="'+(X(z)-55)+'" height="12" rx="1"/>';
  else g+='<circle cx="'+X(z)+'" cy="'+y+'" r="'+(person===i?8:5)+'"/>';
  g+='<text x="'+(X(z)+(strip?0:12))+'" text-anchor="'+(strip?'middle':'start')+'" y="'+(y+(strip?21:5))+'" font-weight="'+(i===person?700:450)+'">'+z+'</text></g>';
 });
 return g+'</svg>';
}
function study(){
 const rows=times.map((z,i)=>'<tr data-pick="'+i+'" class="'+(picked===i?'hi':'')+'"><td><button class="bare" data-pick="'+i+'">#'+(i+1)+'</button></td><td>'+z+'</td></tr>').join('');
 const table='<table><thead><tr><th>Osoba</th><th>Minuty</th></tr></thead><tbody>'+rows+'</tbody></table>';
 const lab=['Punkty ułatwiają porównanie położenia.','Długość słupka pokazuje czas od zera.','Każda kropka to osoba. Dwa poziomy rozdzielają etykiety.'][$('graph').selectedIndex];
 return '<div class="stage"><div class="tools"><strong>Osoba '+(picked+1)+' · '+times[picked]+' min</strong>'+btn('pick','Kolejna osoba →')+'</div>'+(k===0?table:(v===5?'<div class="pair">'+table+plot()+'</div>':plot()))+(k===2?formula():k===1?'<p class="note">'+lab+'</p>':'')+'</div>';
}
const designs=[
 ['Strzałka w kole','Spójna z nawigacją wzoru. Małe koło wskazuje kierunek, ale z daleka może być słabo widoczne.'],
 ['Marginalia','Nawiasy oddzielają akcje od tekstu. Przy wzorach mogą wyglądać jak część zapisu.'],
 ['Papier','Jasne pola łatwo zauważyć na ekranie dotykowym. Przy wielu akcjach zajmują więcej miejsca.'],
 ['Długa strzałka','Kierunek widać z daleka. Przy długich podpisach potrzeba więcej szerokości.']
];
function arrow(direction){
 return '<svg class="direction" aria-hidden="true" viewBox="0 0 32 20" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linecap="round" stroke-linejoin="round"><path d="M2 10H29M22 3L29 10L22 17"/></svg>';
}
function face(kind,role,label){
 const prev=role==='back',nav=prev||role==='next'||role==='pick';
 const plain=label.replace(/^‹ | [›→]$/g,'');
 if(kind===4)return '<span class="bracket" aria-hidden="true">[</span>'+plain+'<span class="bracket" aria-hidden="true">]</span>';
 if(!nav)return plain;
 const mark=kind===6?arrow():'<span class="arrow" aria-hidden="true">›</span>';
 return prev?mark+plain:plain+mark;
}
function dressButtons(){
 const kind=$('buttons').selectedIndex;
 demo.dataset.kind=kind;
 for(const el of demo.querySelectorAll('.tools button[data-action],footer button.primary,footer button[data-action=back]')){
   el.dataset.label??=el.textContent;
   el.innerHTML=kind<3?el.dataset.label:face(kind,el.dataset.action,el.dataset.label);
 }
}
designs.forEach(([name],i)=>{
 $('buttons').add(new Option(name));
 const sample=document.createElement('button');
 sample.dataset.kind=i+3;
 sample.setAttribute('aria-label','Zastosuj styl '+name);
 sample.innerHTML='<small>'+name+'</small><span class="duo">'+['back','next'].map((role,j)=>'<span class="sample" data-action-view="'+role+'">'+face(i+3,role,j?'Dalej':'Wstecz')+'</span>').join('')+'</span>';
 sample.onclick=()=>{$('buttons').selectedIndex=i+3;settings()};
 $('samples').append(sample);
});
$('buttons').selectedIndex=4;
function settings(){
 const kind=$('buttons').selectedIndex;
 document.body.dataset.buttons=kind;
 $('why').textContent=['Tekst i kreska · najmniej tuszu, trudniej dostrzec akcję.','Obrys · czytelny cel, słabsza hierarchia akcji.','Akcent · łatwo znaleźć główną akcję z końca sali.'][kind]||designs[kind-3][1];
 for(const el of $('samples').children)el.setAttribute('aria-pressed',String(+el.dataset.kind===kind));
 dressButtons();
}
$('buttons').onchange=settings;
$('graph').onchange=()=>{if(x!==3){x=3;$('example').selectedIndex=3}if(k===0)k=1;render()};
function selectPerson(el){
 picked=Number(el.dataset.pick);
 const stage=demo.querySelector('.stage');
 stage.querySelector('strong').textContent='Osoba '+(picked+1)+' · '+times[picked]+' min';
 stage.querySelectorAll('tr[data-pick]').forEach(r=>r.classList.toggle('hi',+r.dataset.pick===picked));
 const chart=stage.querySelector('.plot');
 if(chart)chart.outerHTML=plot();
 if(el.tagName.toLowerCase()==='g')stage.querySelector('g[data-pick="'+picked+'"]').focus({preventScroll:true});
}
demo.addEventListener('keydown',e=>{if(e.target.matches('g[data-pick]')&&['Enter',' '].includes(e.key)){e.preventDefault();selectPerson(e.target)}});
settings();

// Oddzielny przykład pozostaje w stylu Marginalia podczas porównywania makiet.
(function(){
 const panel=$('family'),steps=[...panel.querySelectorAll('nav button')],choices=[...$('variables').children];
 let step=1,variable=2,records=data.slice(),revealed=false;
 const label=(button,text)=>button.innerHTML=face(4,'action',text);
 $('familyIcon').innerHTML=svg(0);
 $('restart').innerHTML=svg(4);
 $('enlarge').innerHTML=svg(3);
 for(const button of [...choices,...$('draw').children,$('prev'),$('advance')])label(button,button.textContent);
 const questions=['Co opisuje wyróżniony wiersz?','Co łączy wartości w wybranej kolumnie?','Co się zmienia po dodaniu 100 osób?'];
 const guidance=['Każdy student zajmuje jeden wiersz.','Wybierz zmienną lub dolosuj osoby.','Porównaj liczbę wierszy i kolumn.'];
 function update(){
  steps.forEach((b,i)=>i===step?b.setAttribute('aria-current','step'):b.removeAttribute('aria-current'));
  choices.forEach((b,i)=>{b.setAttribute('aria-pressed',String(i===variable&&step!==0));b.disabled=step===0});
  $('prev').disabled=step===0;$('advance').disabled=step===2;
  const last=records.at(-1),n=records.length;
  $('people').innerHTML=records.slice(-6).map((r,j)=>'<tr>'+r.map((t,i)=>'<td class="'+((step===0?j===5:i===variable+1)?'hi':'')+'">'+t+'</td>').join('')+'</tr>').join('');
  panel.querySelectorAll('th').forEach((th,i)=>th.classList.toggle('hi',step!==0&&i===variable+1));
  $('total').textContent=(n>6?'Ostatnie 6 obserwacji   ·   ':'')+'n = '+n;
  $('question').textContent=questions[step];$('guide').textContent=guidance[step];
  label($('reveal'),revealed?'Ukryj odpowiedź':'Pokaż odpowiedź');
  $('reveal').setAttribute('aria-expanded',String(revealed));
  $('answer').hidden=!revealed;
  $('answer').textContent=['To dane jednej osoby (nr '+last[0]+'). Jej dojazd trwa '+last[3]+' min.', ['Każda liczba oznacza rok studiów jednej osoby.','Każda odpowiedź mówi, czy dana osoba mieszka w akademiku.','Każda liczba oznacza czas dojazdu jednej osoby w minutach.'][variable],'Przybywa 100 wierszy. Tabela nadal ma pięć kolumn.'][step];
 }
 function move(i){step=i;revealed=false;update()}
 steps.forEach((b,i)=>b.onclick=()=>move(i));
 choices.forEach((b,i)=>b.onclick=()=>{variable=i;update()});
 Array.from($('draw').children).forEach((b,i)=>b.onclick=()=>{
  const rand=m=>Math.floor(Math.random()*m);
  for(let j=0;j<[1,10,100][i];j++)records.push([2000+records.length,1+rand(5),rand(2)?'tak':'nie',5+rand(96),rand(2)?'tak':'nie']);
  update();
 });
 $('restart').onclick=()=>{records=data.slice();variable=2;move(0)};
 $('reveal').onclick=()=>{revealed=!revealed;update()};
 $('prev').onclick=()=>move(step-1);$('advance').onclick=()=>move(step+1);
 $('enlarge').onclick=()=>{
  const open=panel.classList.toggle('big');
  $('enlarge').title=open?'Zamknij':'Powiększ';
  $('enlarge').setAttribute('aria-label',$('enlarge').title);
  for(const node of document.querySelectorAll('main > :not(#marginalia),#marginalia header'))node.inert=open;
 };
 update();
})();

(function(){
 const variants=[
  ['Narożniki','Cztery kąty wyznaczają pole kliknięcia i zostawiają dużo bieli.','Mogą przypominać narzędzie kadrowania lub powiększania.'],
  ['Otwarta ramka','Mocniejsze boki przypominają nawiasy. Cienka podstawa spaja etykietę w jeden przycisk.','Na słabym rzutniku podstawa może zniknąć.'],
  ['Klawisz','Dolna krawędź sugeruje, że element da się nacisnąć. Dobrze działa przy losowaniu.','Długi rząd klawiszy może odciągać wzrok od tabeli.'],
  ['Cienka ramka','Prosty kontur wyraźnie oddziela akcję od tekstu i pasuje do linii kroków.','Przy wielu opcjach obok siebie powstaje druga siatka nad tabelą.'],
  ['Marginalia z tłem','Kremowe pole odróżnia nawiasy od zapisu matematycznego.','W pobliżu wzorów nawiasy nadal mogą wyglądać jak część wyrażenia.']
 ];
 const family=$('family'),group=$('five');
 function select(i){
  family.dataset.shape=i;
  [...group.children].forEach((el,j)=>el.setAttribute('aria-pressed',String(i===j)));
  const [name,plus,minus]=variants[i];
  $('buttonNotes').innerHTML='<h3>'+name+'</h3><div><small>Zaleta</small><p>'+plus+'</p></div><div><small>Ryzyko</small><p>'+minus+'</p></div><div><small>Sprawdź w działaniu</small><p>Zmień kolumnę, dodaj 10 osób i przejdź dalej. Zmiana stylu zachowa dane i krok.</p></div>';
 }
 variants.forEach(([name],i)=>{
  const el=document.createElement('button');
  el.type='button';el.dataset.shape=i;
  el.setAttribute('aria-label','Wypróbuj styl '+name);
  el.innerHTML='<span class="sampleName"><i></i>'+name+'</span>'+['Dalej','Wstecz','+10','Niedostępny'].map((t,j)=>'<span aria-hidden="true" class="specimen s'+j+'">'+face(4,'action',t)+'</span>').join('');
  el.onclick=()=>select(i);
  group.append(el);
 });
 select(1);
 new MutationObserver(()=>group.inert=family.classList.contains('big')).observe(family,{attributes:true,attributeFilter:['class']});
})();

// Dwa widoki tej samej próby. Wybór osoby nie przewija kart wzoru.
(function(){
 const host=$('twins'),chart=$('projectionGraph');
 let stage=2,person=5;
 const framed=(key,title)=>'<button class="openFrame" data-op="'+key+'">'+title+'</button>';
 host.innerHTML=['A+B · Minimum','F · Powiązania'].map((name,i)=>`
 <article class="twin" data-layout="${i}">
 <span class="tag">Prototyp ${name}</span>
 <div class="title"><span class="icon">${svg(2)}</span><h2>Ile trwa dojazd na uczelnię?</h2>
 <button class="bare" data-op="zoom" aria-label="Powiększ" title="Powiększ">${svg(3)}</button></div>
 <nav class="steps" aria-label="Etapy przykładu">${['Tabela','Wykres','Wzór'].map((t,j)=>'<button data-op="'+j+'"><b>'+(j+1)+'</b> '+t+'</button>').join('')}</nav>
 <div class="stage"><div class="row"><strong></strong>${framed('pick','Kolejna osoba')}</div>
 <div class="view"><table><thead><tr><th>Osoba</th><th>Min</th></tr></thead><tbody>${times.map((z,j)=>'<tr data-student="'+j+'"><td><button class="bare" aria-label="Osoba '+(j+1)+'">#'+(j+1)+'</button></td><td>'+z+'</td></tr>').join('')}</tbody></table><div class="drawing"></div></div>
 ${formula()}</div>
 <footer><button class="bare" data-op="reset" title="Zacznij od nowa" aria-label="Zacznij od nowa">${svg(4)}</button><div class="row">${framed('back','Wstecz')}${framed('next','Dalej')}</div></footer>
 </article>`).join('');
 function update(){
  for(const panel of host.children){
   panel.dataset.phase=stage;
   panel.querySelectorAll('nav button').forEach((el,j)=>j===stage?el.setAttribute('aria-current','step'):el.removeAttribute('aria-current'));
   panel.querySelector('strong').textContent='Osoba '+(person+1)+' · '+times[person]+' min';
   panel.querySelectorAll('tbody tr').forEach((el,j)=>el.classList.toggle('hi',j===person));
   panel.querySelector('table').hidden=stage>0&&panel.dataset.layout==='0';
   panel.querySelector('.drawing').innerHTML=stage?plot(chart.selectedIndex,stage,person):'';
   panel.querySelector('.lc-fs').hidden=stage!==2;
   panel.querySelector('[data-op=back]').disabled=stage===0;
   panel.querySelector('[data-op=next]').disabled=stage===2;
  }
 }
 function zoom(panel){
  const open=panel.classList.toggle('big');
  const control=panel.querySelector('[data-op=zoom]');
  control.title=open?'Zamknij':'Powiększ';control.setAttribute('aria-label',control.title);
  for(const node of document.querySelectorAll('main > :not(#projekcja),#projekcja header,.twin'))if(node!==panel)node.inert=open;
 }
 host.addEventListener('click',e=>{
  const target=e.target.closest('[data-op],[data-student],[data-pick]');
  if(!target)return;
  const op=target.dataset.op;
  if(op==='zoom')return zoom(target.closest('article'));
  if(op==='reset'){
   stage=0;person=5;
   host.querySelectorAll('[data-lc-fs-dot="0"]').forEach(dot=>dot.click());
  }else if(op==='pick')person=(person+1)%6;
  else if(op==='back')stage--;
  else if(op==='next')stage++;
  else if(op!==undefined)stage=+op;
  else person=+(target.dataset.student??target.dataset.pick);
  const panel=target.closest('article');
  update();
  if(target.hasAttribute('data-pick'))panel.querySelector('[data-pick="'+person+'"]').focus({preventScroll:true});
 });
 host.addEventListener('keydown',e=>{
  if(e.target.matches('[data-pick]')&&['Enter',' '].includes(e.key)){e.preventDefault();e.target.dispatchEvent(new MouseEvent('click',{bubbles:true}))}
 });
 document.addEventListener('keydown',e=>{const panel=host.querySelector('.big');if(panel&&e.key==='Escape')zoom(panel)});
 chart.onchange=()=>{if(!stage)stage=1;update()};
 update();
})();
