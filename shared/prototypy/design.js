function scatterArt(key, data, variant) {
  const quartet = key === '5.1', direction = key === '4.2';
  const [left,right,bottom,top] = quartet ? [2,20,2,14] : direction ? [-3.3,3.3,-3.3,3.3] : [-3.5,3.5,-2,11];
  const w = data.length===1 ? 390 : 230;
  const X = x=>36+w*(x-left)/(right-left), Y = y=>225-182*(y-bottom)/(top-bottom);
  const decimal = n=>String(n).replace('.',',').replace('-','−');
  return '<div class="st-scatter'+(quartet?' st-quartet':'')+'">'+data.map(({x,y,r,fit,ellipse},i)=>{
    const text = (u,v,s)=>'<text x="'+u+'" y="'+v+'" text-anchor="middle" fill="currentColor">'+s+'</text>';
    const path = (d,c,opts='')=>'<path d="'+d+'" stroke="'+c+'" fill="none" '+opts+'/>';
    const label = (quartet?'Zestaw '+(i+1)+' · ':'')+'r = '+(direction?['−0,6 (ujemna)','0 (brak)','+0,6 (dodatnia)'][i]:decimal(r.toFixed(3)));
    let out = text(36+w/2,20,label);
    for(let j=0;j<=4;j++){
      const tx=quartet?4+4*j:-3+1.5*j;
      const ty=quartet?2+j*3:direction?-3+1.5*j:j*2.5;
      out+=path('M'+X(tx)+' 43v182M36 '+Y(ty)+'h'+w,'var(--upwr-rule-soft)')+
        text(X(tx),244,decimal(tx))+text(16,Y(ty)+5,decimal(ty));
    }
    out+=text(16,24,'y')+text(w+53,243,'x');
    if(direction){
      const outline=ellipse.map(([u,v],j)=>(j?'L':'M')+X(u)+' '+Y(v)).join('');
      out+='<path d="'+outline+'" fill="var(--sea)" fill-opacity=".09" stroke="var(--sea)"/>';
    }
    const ends=quartet?[left,right]:[Math.min(...x),Math.max(...x)];
    out+=path(ends.map((v,j)=>(j?'L':'M')+X(v)+' '+Y(fit[0]+fit[1]*v)).join(''),'var(--upwr-accent)',
      'stroke-width="2.5"'+(key==='5.2'?' stroke-dasharray="7 4"':''));
    out+=x.map((v,j)=>'<circle cx="'+X(v)+'" cy="'+Y(y[j])+'" r="'+(quartet?5:3.4)+'" fill="'+
      (quartet || variant==='A'?'var(--sea)':'var(--paper)')+'" fill-opacity=".8" stroke="var(--sea)" stroke-width="1.5"/>').join('');
    return '<svg viewBox="0 0 '+(w+66)+' 257" role="img" aria-label="'+label+'">'+out+'</svg>';
  }).join('')+'</div>';
}

function adaptLists(copy,variant,label) {
  if(variant!=='B') return;
  function disclosure(heading,content,open){
    const row=document.createElement('li'), details=document.createElement('details');
    const summary=document.createElement('summary');
    details.open=open;
    summary.append(...heading);
    details.append(summary,...content);
    row.append(details);
    return row;
  }
  if(label==='Karta projektu'){
    const table=copy.querySelector('table');
    if(table && table.rows.length>4 && table.rows[0].cells.length===2){
      const list=document.createElement('ol');
      list.className='st-folds st-card';
      [...table.tBodies[0].rows].forEach((row,i)=>{
        const num=document.createElement('span');
        num.textContent=String(i+1).padStart(2,'0');
        const text=document.createElement('div');
        text.append(...row.cells[1].childNodes);
        list.append(disclosure([num,...row.cells[0].childNodes],[text],i===0));
      });
      table.replaceWith(list);
      addToggle(list);
    }
  }
  for(const method of copy.querySelectorAll('[data-lc-variants="ch4_method"] [data-lc-variant]')){
    const sections=[...method.querySelectorAll('.lc-status:has(> ul)')];
    if(sections.length!==3) continue;
    const list=document.createElement('ul');
    list.className='st-folds';
    sections[0].before(list);
    sections.forEach((section,i)=>{
      list.append(disclosure([section.firstElementChild],[section.querySelector('ul')],i===0));
      section.remove();
    });
    addToggle(list);
  }
  for(const list of copy.querySelectorAll('ol.pm-steps,ol.case-pipeline,ol.z6p16a-rows,ol.i10p17-rows')){
    const rows=[...list.children];
    if(rows.length<3 || list.querySelector('.z6p21-rowfix') || !rows.every(row=>row.querySelector('.pm-sub,.cp-tools,.z6p16a-text,.i10p17-text'))) continue;
    const active=rows.find(row=>row.matches('.is-current')) || rows[0];
    list.classList.add('st-folds');
    list.closest('[role="img"]')?.setAttribute('role','group');
    const phases=list.parentElement.querySelectorAll('.pm-phase');
    if(phases.length) list.parentElement.querySelector('.pm-phases').hidden=true;
    rows.forEach((row,i)=>{
      const details=document.createElement('details'), summary=document.createElement('summary');
      details.open=row===active;
      summary.append(...row.querySelectorAll('.pm-num,.pm-name,.cp-num,.cp-name,.z6p16a-num,.z6p16a-lbl,.i10p17-num,.i10p17-lbl'));
      details.append(summary,...row.childNodes);
      if(phases.length && i%(rows.length/2)===0) row.append(phases[i?1:0].cloneNode(true));
      row.append(details);
    });
    addToggle(list);
  }
  // Zachowaj wszystkie nagłówki i kolejność punktów w listach opisowych.
  for(const list of copy.querySelectorAll('ul:not([class]),ol:not([class])')){
    if(list.children.length<3 || list.querySelector('input,button,svg,a,details') || list.closest('.lc-stepper,.lc-variants,[hidden]')) continue;
    const rows=[...list.children];
    if(!rows.every(row=>row.firstElementChild?.matches('strong,b') && row.textContent.trimStart().startsWith(row.firstElementChild.textContent) &&
       row.textContent.length-row.firstElementChild.textContent.length>25)) continue;
    list.classList.add('st-folds');
    rows.forEach((row,i)=>{
      const details=document.createElement('details'), summary=document.createElement('summary');
      details.open=i===0;
      summary.append(row.firstElementChild);
      details.append(summary,...row.childNodes);
      row.append(details);
    });
    addToggle(list);
  }
  function addToggle(list){
    const button=document.createElement('button');
    button.type='button';
    button.className='st-toggle lc-action is-outline';
    button.textContent='Rozwiń wszystkie';
    list.before(button);
  }
}

function bindFolds(doc) {
  doc.querySelectorAll('.st-toggle').forEach(button=>{
    const rows=[...button.nextElementSibling.querySelectorAll('details')];
    const full=()=>rows.every(d=>d.open);
    button.onclick=()=>{
      const next=!full();
      rows.forEach(d=>d.open=next);
    };
    rows.forEach(d=>d.ontoggle=()=>button.textContent=full()?'Zwiń wszystkie':'Rozwiń wszystkie');
  });
}

// Uruchamiane tylko w dokumencie prototypu, zanim wystartuje lcSF.
function configureCharts(){
  const lib=window.echarts;
  if(!lib) return;
  const init=lib.init, a=document.documentElement.dataset.st==='A';
  const each=(v,f)=>[v].flat().filter(Boolean).forEach(f);
  lib.init=function(el,theme,options){
    const chart=init.call(lib,el,theme,{...options,renderer:'svg'});
    const set=chart.setOption;
    chart.setOption=function(opt,...args){
      each(opt.series,s=>{
        if(s.type==='custom' && s.encode && s.renderItem) {
          const draw=s.renderItem;
          s.renderItem=function(...coords){
            const r=draw.apply(this,coords);
            if(r?.type==='rect' && r.shape.width>4 && r.shape.height>4) {
              if(a) r.shape.r=Array.isArray(s.encode.x)?[3,3,0,0]:[0,3,3,0];
              else if(!r.style.stroke) r.style={...r.style,stroke:r.style.fill,lineWidth:1.5,fillOpacity:.42};
            }
            return r;
          };
        }
        if(s.type==='bar' && !s.stack) s.itemStyle={borderRadius:a?[5,5,0,0]:0,...s.itemStyle};
        if(s.type==='scatter' && !a && (!s.symbol || s.symbol==='circle') && s.data?.length>5) s.symbol='diamond';
        if(s.type==='line' && !s.step) s.lineStyle={cap:'round',join:'round',...s.lineStyle};
      });
      for(const axis of [opt.xAxis,opt.yAxis]) each(axis,v=>{
        if(v.splitLine?.show) v.splitLine.lineStyle={...v.splitLine.lineStyle,type:a?'solid':'dashed'};
      });
      return set.call(this,opt,...args);
    };
    return chart;
  };
}

function drawStudent(doc,variant){
  const model=doc.querySelector('#ch1_tabela');
  if(!model) return;
  const redraw=()=>model.querySelectorAll('circle.lc-sc-person[cy="-34"]').forEach(head=>{
    const group=head.parentElement;
    group.querySelectorAll('.lc-sc-person').forEach(e=>e.remove());
    const a=variant==='A';
    group.insertAdjacentHTML('beforeend','<g stroke="var(--ink)" stroke-width="2" stroke-linejoin="round" fill="var(--ink)">'+
      '<path d="M-14 23H14L17 58H5L0 33L-4 58H-17Z"/>'+
      '<path fill="var(--sea)" d="M-17 29L-16 4L-21 22L-28 19L-22 -8Q0 -22 22 -8L28 19L21 22L16 4L17 29Z"/>'+
      '<path fill="var(--paper)" d="M-10 -14L0 6L10 -14"/><path fill="var(--sun)" d="M-6 -23H6V-11L0 -7L-6 -11Z"/>'+
      '<ellipse cy="-34" rx="14" ry="16" fill="var(--sun)"/>'+
      (a?'<path d="M-14 -31Q-22 -53 0 -52Q18 -55 14 -33L6 -43Q-3 -36 -14 -38Z"/>':
      '<path d="M-15 -36V-46H15V-36ZM-23 -46L0 -55L23 -46L0 -40Z"/><path stroke="var(--sea)" d="M20 -45V-29"/>')+
      '<path d="M-6 -32h1m10 0h1M-3 -26q3 3 6 0" fill="none"/>'+
      (a?'<path fill="var(--sun)" d="M3 8L22 4L26 26L7 30Z"/>':'<path d="M-12 -35h10v7h-10zM2 -35h10v7H2ZM-2 -33H2" fill="none"/>')+'</g>');
  });
  new MutationObserver(redraw).observe(model,{childList:true,subtree:true});
  redraw();
}

// Zmieniamy wyłącznie sylwetki. Zachowujemy wysokość, szerokość,
// położenie, kodowanie grup kolorem oraz transformacje animowanych rodziców.
function styleScenes(doc,variant){
  const scene=doc.querySelector('.lc-sc,.lc-exp') || doc.querySelector('.lc-sc-svg,.lc-exp-svg');
  if(!scene) return;
  const a=variant==='A';
  const selector='g.lc-sc-person > circle,circle.lc-sc-person,circle.lc-sc-man,rect.lc-sc-bus,rect.lc-exp-die';
  function decorate(el){
    if(el.hasAttribute('data-st-drawn')) return;
    el.setAttribute('data-st-drawn','');
    if(el.matches('.lc-sc-bus')){
      el.setAttribute('rx',a?14:3);
      el.parentElement.insertAdjacentHTML('beforeend','<g pointer-events="none" fill="var(--paper)">'+
        '<path d="M-122 146H-15V148H-122Z"/><circle cx="-98" cy="170" r="4"/><circle cx="-26" cy="170" r="4"/>'+
        (a?'<path d="M-104 127l-9 12v-12zM-78 127l-9 12v-12zM-52 127l-9 12v-12z" opacity=".65"/>':
        '<path d="M-120 155h13v6h-13zM-12 155h9v6h-9z"/>')+'</g>');
      return;
    }
    if(el.matches('.lc-exp-die')){
      const size=+el.getAttribute('width');
      el.setAttribute('rx',size*(a ? .22 : .06));
      el.insertAdjacentHTML('afterend','<path transform="scale('+size/100+')" d="'+
        (a?'M12 77Q12 91 26 91H74Q88 91 88 77':'M6 6H94V94H6Z')+
        '" fill="none" stroke="var(--ink)" stroke-opacity=".35" stroke-width="3"/>');
      return;
    }
    const body=el.nextElementSibling;
    if(!body?.matches('rect,path') || el.getAttribute('cy')==='-34') return;
    const r=+el.getAttribute('r');
    if(r<3) return;
    if(body.matches('rect')){
      const {x,y,width,height}=body.getBBox();
      if(width<=0 || height<=0) return;
      const shape=doc.createElementNS('http://www.w3.org/2000/svg','path');
      shape.setAttribute('class',body.getAttribute('class')||'');
      shape.setAttribute('transform','translate('+x+' '+y+') scale('+width/20+' '+height/34+')');
      shape.setAttribute('d',a?'M0 19L1 5Q2 0 7 0L10 6L13 0Q18 0 19 5L20 19H17L16 9V34H11L10 22L9 34H4V9L3 19Z':
        'M1 18L0 7Q0 0 10 0T20 7L19 18H16V9L15 34H11L10 21L9 34H5L4 9V18Z');
      body.replaceWith(shape);
    }
    el.insertAdjacentHTML('afterend','<g transform="translate('+el.getAttribute('cx')+' '+el.getAttribute('cy')+') scale('+r/10+')" pointer-events="none" fill="var(--paper)">'+
      (a?'<path d="M-7 -1Q-1 0 4 -5L7 -1A7 7 0 0 1-7 -1Z"/>':'<path d="M-7 -3H7V0Q7 7 0 7T-7 0Z"/>')+
      '<path stroke="var(--ink)" stroke-width="2" d="M-4 1h2M2 1h2"/></g>');
  }
  function visit(node){
    if(node.nodeType!==1) return;
    if(node.matches(selector)) decorate(node);
    node.querySelectorAll(selector).forEach(decorate);
  }
  visit(scene);
  new MutationObserver(changes=>changes.forEach(change=>change.addedNodes.forEach(visit)))
    .observe(scene,{childList:true,subtree:true});
}
