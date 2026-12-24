// Zmieniamy wyłącznie warstwy ilustracji. Stan i obsługa zdarzeń należą do widgetu.
const root=document.documentElement;
const key='lc-art';
let current='A',observer;
const preview=new URLSearchParams(location.search).get('grafika');
function readPreference(){
  try{return localStorage.getItem(key);}catch{return null;}
}
function selectStyle(value){
  current=Object.hasOwn(artists,value)?value:'A';
  if(current==='A')root.removeAttribute('data-lc-art');
  else root.dataset.lcArt=current;
}
selectStyle(preview||readPreference());

const svgNS='http://www.w3.org/2000/svg';
function group(){
  return document.createElementNS(svgNS,'g');
}
function frameSlot(node){
  if(node.dataset.artSlot||node.closest('[data-figure-data]'))return;
  const original=group();
  original.append(...node.childNodes);
  node.append(original);
  node.dataset.artSlot='frame';
}
// Tło ulicy powtarza się w każdej klatce animacji autobusu. Jedna definicja
// pozwala zostawić przesunięcia i zegar w rękach skryptu sceny.
function movingArt(data,mood){
  if(!['town','vehicle','actor'].includes(data.artSlot))return alternate(current,data,mood);
  const id='lcMoving'+current+data.artSlot+[data.role,data.coat,mood].join('').replace(/[^a-z0-9]/gi,'');
  if(!document.getElementById(id)){
    const drawing=group();
    drawing.id=id;
    drawing.innerHTML=alternate(current,data,mood);
    document.getElementById('lc-materials').append(drawing);
  }
  return '<use href="#'+id+'"/>';
}
function drawSlot(slot){
  if(slot.closest('[data-figure-data],[data-original-front]')||slot.dataset.drawn===current||slot.parentElement?.closest('[data-art-slot]'))return;
  const original=slot.firstElementChild;
  if(!original)return;
  const mood=original.querySelector('[data-expression]:not([display])')?.dataset.expression||slot.dataset.mood;
  const variant=group();
  variant.classList.add('lc-alt');
  variant.setAttribute('stroke','none');
  variant.setAttribute('pointer-events','none');
  variant.setAttribute('aria-hidden','true');
  if(slot.dataset.artSlot==='frame'){
    variant.innerHTML=storyFrame(current,slot.dataset.landscape,original);
  }else if(mood?.includes(',')){
    variant.innerHTML=mood.split(',').map((m,j)=>'<g class="court-mood mood-'+(j+1)+'">'+alternate(current,slot.dataset,m)+'</g>').join('');
  }else variant.innerHTML=movingArt(slot.dataset,mood)||'';
  if(!variant.childNodes.length)return;
  if(slot.lastElementChild!==original)slot.lastElementChild.replaceWith(variant);
  else slot.append(variant);
  slot.dataset.drawn=current;
}
function collect(node,selector,fn){
  if(node.matches(selector))fn(node);
  if(node.childElementCount)node.querySelectorAll(selector).forEach(fn);
}
function decorate(node){
  if(!node.isConnected||node.closest('.lc-alt,.lc-ec,math,.MathJax,#lc-materials'))return;
  collect(node,'[data-landscape]',frameSlot);
  collect(node,'[data-art-slot]',drawSlot);
  collect(node,scenery,surface);
}
function refresh(){
  observer.disconnect();
  if(current==='A'){
    document.querySelectorAll('[data-drawn] > .lc-alt').forEach(n=>{
      delete n.parentElement.dataset.drawn;
      n.remove();
    });
    return;
  }
  decorate(document.body);
  observer.observe(document.body,{subtree:true,childList:true});
}
function startArt(){
  const t=toolsFor('F','kit','calm','lcShared');
  const bank=document.createElementNS(svgNS,'svg');
  bank.setAttribute('width','0');
  bank.setAttribute('height','0');
  bank.setAttribute('aria-hidden','true');
  bank.style.position='absolute';
  bank.innerHTML=t.defs+isometric(t).defs+'<defs id="lc-materials"></defs>';
  document.body.append(bank);
  observer=new MutationObserver(changes=>{
    for(const change of changes){
      for(const node of change.addedNodes){
        if(node.nodeType!==1||!node.childElementCount)continue;
        if(!node.parentElement?.closest('[data-art-slot]'))decorate(node);
      }
    }
  });
  const order=['A',...Object.keys(artists)];
  document.addEventListener('keydown',event=>{
    if(event.code!=='Digit7'||!event.ctrlKey||!event.shiftKey||event.metaKey||event.altKey||
       event.defaultPrevented||event.repeat||event.isComposing)return;
    const target=event.target;
    if(target.isContentEditable||target.closest?.('input, textarea, select, [role="textbox"]'))return;
    event.preventDefault();
    selectStyle(order[(order.indexOf(current)+1)%order.length]);
    try{localStorage.setItem(key,current);}catch{}
    if(preview&&new URLSearchParams(location.search).has('grafika')){
      const url=new URL(location.href);
      url.searchParams.delete('grafika');
      history.replaceState(history.state,'',url);
    }
    refresh();
  });
  refresh();
}
if(document.readyState==='loading')document.addEventListener('DOMContentLoaded',startArt);
else startArt();
