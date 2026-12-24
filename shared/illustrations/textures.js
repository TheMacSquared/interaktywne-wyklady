// Oprócz wymiennych obiektów kadry mają indywidualne rekwizyty. Ich kontur
// i położenie niosą treść (np. zasięg powodzi). Zachowujemy punkty odniesienia.
// Przetwarzamy wyłącznie statyczne plany ilustracji, nigdy serie danych.
const scenery='[data-landscape],.st-panorama,.st-london,.risk-opening svg';
const pathCache=new Map();
let raster;
function stepped(shape,grid){
  if(!window.Path2D||!shape.getBBox)return '';
  const d=shape.getAttribute('d');
  if(!d||!/[QCAL]/i.test(d))return '';
  const key=grid+' '+d;
  if(pathCache.has(key))return pathCache.get(key);
  const {x,y,width,height}=shape.getBBox();
  if(Math.min(width,height)<grid*4||width*height>400000)return '';
  const w=Math.ceil(width/grid),h=Math.ceil(height/grid);
  if(!raster)raster=document.createElement('canvas').getContext('2d',{willReadFrequently:true});
  raster.canvas.width=w;
  raster.canvas.height=h;
  const dx=width/w,dy=height/h;
  raster.setTransform(1/dx,0,0,1/dy,-x/dx,-y/dy);
  raster.fill(new Path2D(d));
  const pixels=raster.getImageData(0,0,w,h).data;
  const rnd=v=>Math.round(v*100)/100;
  let outline='';
  for(let row=0;row<h;row++){
    let left=-1;
    for(let col=0;col<=w;col++){
      const filled=col<w&&pixels[4*(row*w+col)+3]>120;
      if(filled&&left<0)left=col;
      if(!filled&&left>=0){
        outline+='M'+rnd(x+left*dx)+' '+rnd(y+row*dy)+'H'+rnd(x+col*dx)+'V'+rnd(y+(row+1)*dy)+'H'+rnd(x+left*dx)+'Z';
        left=-1;
      }
    }
  }
  if(pathCache.size<900)pathCache.set(key,outline);
  return outline;
}

const textures=new Map();
function material(fill,style){
  const key=style+fill;
  if(textures.has(key))return textures.get(key);
  const [ink,paper,deep,sun,fire,light]=paints[style];
  const [r,g,b]=fill.slice(1).match(/../g).map(n=>parseInt(n,16));
  const luminance=(r*3+g*6+b)/10;
  const tone=luminance<55?ink:luminance>219?paper:r>g+26?(g>155?sun:fire):luminance<130?deep:light;
  const strength=style==='B'?70:style==='F'?46:52;
  const base='color-mix(in srgb,'+tone+' '+strength+'%,'+fill+')';
  let paint=base;
  if(style==='B'||style==='F'){
    const id='lcMaterial'+textures.size;
    const defs=document.getElementById('lc-materials');
    defs.insertAdjacentHTML('beforeend',style==='B'?
      '<pattern id="'+id+'" width="5" height="5" patternUnits="userSpaceOnUse" patternTransform="rotate(22)"><rect width="5" height="5" fill="'+base+'"/><circle cx="2" cy="2" r="1.1" fill="'+ink+'" opacity=".27"/></pattern>':
      '<linearGradient id="'+id+'" x2=".42" y2="1"><stop stop-color="'+base+'"/><stop offset=".54" stop-color="'+fill+'"/><stop offset="1" stop-color="color-mix(in srgb,'+ink+' 45%,'+fill+')"/></linearGradient>');
    paint='url(#'+id+') '+fill;
  }
  textures.set(key,paint);
  return paint;
}
function surface(node){
  if(node.closest('[data-art-slot]'))return;
  for(const shape of node.querySelectorAll('path[fill^="#"],rect[fill^="#"],ellipse[fill^="#"]')){
    if(shape.closest('[data-art-slot],[data-figure-data],defs,clipPath')||shape.getAttribute('stroke'))continue;
    const color=shape.getAttribute('fill');
    if(!/^#[\da-f]{6}$/i.test(color)||shape.style.fill)continue;
    if(shape.localName==='rect'&&Math.min(+shape.getAttribute('width'),+shape.getAttribute('height'))<8)continue;
    shape.style.setProperty('--illustration-fill',material(color,current));
    shape.classList.add('lc-surface');
    if(shape.localName==='path'&&(current==='E'||current==='G')){
      const path=stepped(shape,current==='E'?4:2.5);
      if(path)shape.style.setProperty('--illustration-path','path("'+path+'")');
    }
  }
}
