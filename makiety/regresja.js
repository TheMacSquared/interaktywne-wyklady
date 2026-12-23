if(regression){
document.body.classList.add('reg');
document.title='Suwaki regresji · Pracownia wykładów';
document.querySelector('header').innerHTML=`<small>Pracownia wykładów / Prototypy</small> · <a href="suwaki.html">← Średnie grup</a>
<h1>Jak sterować prostą regresji?</h1>
<p>Po lewej zmieniasz wpływ nauki na przewidywany wynik. Po prawej masz też wyraz wolny i trzy kolejne współczynniki. Wszystkie makiety korzystają z tych samych ustawień.</p>
<span class="formula">ŷ = b₀ + b₁x₁ + b₂x₂ + b₃x₃ + b₄x₄</span>
<p>Przykład symulowany. Zmienne są standaryzowane. Każda prosta pokazuje zmianę wyniku w punktach od −1 do +1 odchylenia standardowego przy pozostałych zmiennych równych zero. Wyraz wolny jest wspólny dla obu kolumn.</p>`;
const labels=['Wyraz wolny','Nauka','Sen','Stres','Frekwencja'],symbols=['b₀','b₁','b₂','b₃','b₄'];
const initial=[55,12,4,-9,6.5],values=initial.slice(),nav=document.querySelector('nav');
const types=[
 ['Linijka','Skala','Przesuń b₁ przez zero. Zobacz, jak prosta zmienia kierunek.','Podziałka pokazuje znak i odległość od zera. Przy pięciu parametrach zabiera dużo miejsca.'],
 ['Mikser','Mikser','Środkowa kreska oznacza zerowe nachylenie.','Wspólne zero pozwala szybko porównać znaki i wielkości współczynników. Wyraz wolny ma osobną skalę.'],
 ['Klawisz na prowadnicy','Klawisz','Przeciągnij klawisz. Wypełnienie biegnie od zera do wartości współczynnika.','Uchwyt pasuje do przycisków wykładu. Przy małych zmianach może przysłaniać zero.'],
 ['Edytowalna wartość','Liczba','Wpisz wartość lub przeciągnij liczbę w poziomie. Shift pozwala na drobniejsze ruchy.','Wygodne do wpisania konkretnego modelu. Położenie zera jest mniej oczywiste.'],
 ['Suwak i miniatura zależności','Kontekst','Miniatura pokazuje kierunek i siłę nachylenia. Zmiana b₀ przesuwa wszystkie proste.','Widać jednocześnie znak, wartość i kształt zależności. Przy wąskim torze trudniej ustawić dokładną liczbę.'],
 ['Uchwyt na prostej','Wykres','Przeciągnij bordowy punkt w górę lub w dół. Środek prostej pozostaje na tej samej wysokości.','Ruch pokazuje znaczenie parametru. Przy pięciu parametrach każdy wykres potrzebuje własnej osi i miejsca.']
];
let active=1;
const fmt=v=>v.toFixed(1).replace('.',',').replace('-','−');
const min=i=>i?-20:30,max=i=>i?20:70;
const charts=[],rows=[],equations=[];
function chart(i,mode){
 const box=document.createElement('div'), mini=mode==='mini',direct=mode==='direct';
 if(!mini)box.innerHTML='<div class="caption"><span></span><output></output></div>';
 const svg=document.createElementNS('http://www.w3.org/2000/svg','svg');
 svg.setAttribute('viewBox',mini?'0 0 320 148':'0 0 320 166');
 svg.setAttribute('class',mini?'mini':'chart');
 if(direct){
  svg.setAttribute('role','slider');svg.setAttribute('tabindex','0');
  svg.setAttribute('aria-valuemin',min(i));svg.setAttribute('aria-valuemax',max(i));
  svg.setAttribute('aria-orientation','vertical');
  let dragging=false,offset=0;
  function point(e){return new DOMPoint(e.clientX,e.clientY).matrixTransform(svg.getScreenCTM().inverse())}
  svg.onpointerdown=e=>{
   if(e.button!==0)return;
   dragging=true;svg.setPointerCapture(e.pointerId);svg.focus({preventScroll:true});
   const y=point(e).y,handle=136-1.2*(values[0]+(i?values[i]:0));
   offset=Math.abs(y-handle)<12?y-handle:0;
   svg.onpointermove(e);
  };
  svg.onpointermove=e=>{if(dragging)set(i,(136-point(e).y+offset)/1.2-(i?values[0]:0))};
  svg.onpointerup=svg.onpointercancel=()=>dragging=false;
  svg.onkeydown=e=>{
   const d={ArrowLeft:-.5,ArrowDown:-.5,ArrowRight:.5,ArrowUp:.5,PageUp:5,PageDown:-5,Home:min(i)-values[i],End:max(i)-values[i]}[e.key];
   if(d!==undefined){e.preventDefault();set(i,values[i]+d)}
  };
 }else svg.setAttribute('role','img');
 box.append(svg);
 charts.push({box,svg,i,mini,direct});
 return mini?svg:box;
}
function draw({box,svg,i,mini,direct}){
 const k=i===null?active:i, b=values[0],m=k?values[k]:0;
 const name=symbols[k]+' · '+labels[k],v=fmt(values[k]),y=136-1.2*b;
 svg.setAttribute('aria-label',name+(direct?'':', '+v+' pkt'));
 if(direct){svg.setAttribute('aria-valuenow',values[k]);svg.setAttribute('aria-valuetext',v+' pkt')}
 if(!mini){box.querySelector('span').textContent=name;box.querySelector('output').textContent=v+' pkt'}
 const handleX=k?286:162,handleY=y-1.2*m;
 svg.innerHTML=`<g aria-hidden="true">
 <rect x="38" y="16" width="248" height="120" fill="#faf8f3"/>
 <path d="M38 16H286 M38 76H286 M38 136H286 M162 16V136" stroke="#cec4b4" stroke-width="${mini?3:1}"/>
 ${mini?'':`<g font-family="monospace" fill="#6b6257" font-size="13" text-anchor="end"><text x="32" y="21">100</text><text x="32" y="81">50</text><text x="32" y="140">0</text></g>
 <g text-anchor="middle" fill="#6b6257" font-size="13"><text x="38" y="155">${k?'−1':''}</text><text x="162" y="155">${k?'0':'Wszystkie x = 0'}</text><text x="286" y="155">${k?'+1':''}</text></g>`}
 <path d="M38 ${y}H286" stroke="#978872" stroke-width="${mini?3:1.4}" stroke-dasharray="5 4"/>
 <path d="M38 ${y+1.2*m}L286 ${handleY}" stroke="#416e8a" stroke-width="${mini?8:3}" stroke-linecap="round"/>
 ${k?'<rect x="158" y="'+(y-4)+'" width="8" height="8" fill="#28495c"/>':''}
 ${direct?'<path d="M'+handleX+' 16V136" stroke="#721d30" stroke-dasharray="2 4"/>':''}
 <circle cx="${handleX}" cy="${handleY}" r="${mini?11:direct?9:5}" fill="#721d30" stroke="white" stroke-width="2"/>
 </g>`;
}
function set(i,v,editing){
 if(!Number.isFinite(v))return;
 values[i]=Math.max(min(i),Math.min(max(i),Math.round(v*2)/2));active=i;
 for(const r of rows){
  const n=values[r.i],pct=100*(n-min(r.i))/40,base=r.i?50:0;
  for(const [key,val] of [['at',pct],['lo',Math.min(pct,base)],['hi',Math.max(pct,base)]])r.el.style.setProperty('--'+key,val+'%');
  if(r.input!==editing)r.input.value=n;
  r.input.setAttribute('aria-valuetext',fmt(n)+' pkt');
  if(r.out)r.out.textContent=fmt(n);
 }
 for(const {el,multi} of equations)el.textContent='ŷ = '+fmt(values[0])+values.slice(1,multi?5:2).map((v,j)=>(v<0?' − ':' + ')+fmt(Math.abs(v))+'x'+'₁₂₃₄'[j]).join('');
 charts.forEach(draw);
}
function row(l,i,multi){
 const el=document.createElement('div');el.className='control '+(i?'slope':'intercept');
 el.innerHTML='<span class="name"><i>'+symbols[i]+'</i>'+labels[i]+'</span>'+(l==='D'?'<div class="scrub"><input type="number"></div>':'<div class="track"><div class="rail"></div><div class="knob"></div>'+(l==='A'?'<span class="val"></span>':'')+'<input type="range"></div>'+(l==='A'?'':'<span class="val"></span>'));
 const input=el.querySelector('input');
 input.min=min(i);input.max=max(i);input.step=.5;
 input.setAttribute('aria-label',l+' · '+(multi?'pięć parametrów':'jeden parametr')+' · '+labels[i]);
 input.oninput=()=>set(i,input.valueAsNumber,l==='D'?input:null);
 rows.push({el,input,i,out:el.querySelector('.val')});
 if(l==='E')el.append(chart(i,'mini'));
 if(l==='D'){
  const zone=el.querySelector('.scrub');let drag;
  input.onblur=()=>input.value=values[i];
  input.onkeydown=e=>{if(e.key==='Enter')input.blur()};
  zone.onpointerdown=e=>{if(!e.button){drag={x:e.clientX,v:values[i]};zone.setPointerCapture(e.pointerId)}};
  zone.onpointermove=e=>{if(drag&&Math.abs(e.clientX-drag.x)>3){drag.moved=true;set(i,drag.v+(e.clientX-drag.x)/(e.shiftKey?16:5))}};
  zone.onpointerup=()=>{if(drag&&!drag.moved){input.focus();input.select()}drag=null};
  zone.onpointercancel=()=>drag=null;
 }
 return el;
}
types.forEach(([title,short,tip,reason],j)=>{
 const l='ABCDEF'[j],s=document.createElement('section');s.id=s.className=l;
 nav.insertAdjacentHTML('beforeend','<a href="#'+l+'">'+l+'<span> · '+short+'</span></a>');
 s.innerHTML='<h2><span class="tag">'+l+'</span>'+title+'</h2><div class="pair"></div><div class="foot"><b>Na zajęciach</b> '+reason+'</div>';
 for(const multi of [false,true]){
  const panel=document.createElement('article');panel.className=multi?'multi':'single';
  panel.innerHTML='<div class="head"><b>'+(multi?'Pięć parametrów':'Jeden parametr')+'</b><small>Wynik · pkt</small></div><div class="plot"></div>';
  const plot=panel.querySelector('.plot');
  if(l==='F')plot.className='control';
  for(const i of multi?[0,1,2,3,4]:[1]){
   plot.append(l==='F'?chart(i,'direct'):row(l,i,multi));
   if(l==='A'&&(i===0||i===(multi?4:1)))plot.insertAdjacentHTML('beforeend','<div class="limits">'+(i?'<span>−20</span><span>0</span><span>+20</span>':'<span>30</span><span>50</span><span>70</span>')+'</div>');
  }
  const eq=document.createElement('div');eq.className='equation';panel.append(eq);equations.push({el:eq,multi});
  if(l!=='F')panel.append(chart(multi?null:1,'preview'));
  const help=multi?(l==='F'?'Środkowy uchwyt zmienia wyraz wolny. Cztery pozostałe zmieniają nachylenia.':'Wykres śledzi ostatnio zmieniany parametr. Zakres b₀ od 30 do 70, pozostałych od −20 do 20.') :tip;
  panel.insertAdjacentHTML('beforeend','<p class="hint">'+help+'</p>');
  s.querySelector('.pair').append(panel);
 }
 document.querySelector('#all').append(s);
});
const reset=document.createElement('button');reset.textContent='↺ Reset';
reset.onclick=()=>{values.splice(0,5,...initial);set(1,initial[1])};nav.append(reset);reset.click();
function highlight(){
 const here=[...document.querySelectorAll('section')].filter(s=>s.getBoundingClientRect().top<=125).pop();
 for(const a of nav.querySelectorAll('a'))a.classList.toggle('current',a.hash==='#'+(here?.id||'A'));
}
addEventListener('scroll',highlight);highlight();
}
