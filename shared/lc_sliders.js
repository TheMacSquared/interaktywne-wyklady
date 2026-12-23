// Jedynym źródłem wartości, kroku i granic pozostaje input[type=range].
(function () {
  'use strict';
  const controls = new WeakMap();
  const format = n => String(n).replace('.', ',').replace('-', '−');
  const previews = {
    ch1_beta_b0:'offset', ch1_beta_b1:'slope', ch1_beta_sigma:'noise',
    ch5_mu:'mean', ch5_sigma:'spread', z6p4_mu:'mean', z6p4_sd:'spread',
    c7p16_beta:'shape', c7p16_eta:'scale', ch5_b0:'logOffset', ch5_b1:'logSlope'
  };
  function preview(type, v, t) {
    const line = (y1,y2) => '<path d="M4 '+y1+' L72 '+y2+'" stroke="currentColor" stroke-width="2.5"/>';
    const dot = (x,y,r) => '<circle cx="'+x+'" cy="'+y+'" r="'+r+'" fill="currentColor"/>';
    let shape;
    if (type === 'offset') shape = line(32-26*t,32-26*t)+dot(4,32-26*t,3);
    else if (type === 'slope') shape = line(20+5*v,20-5*v)+dot(38,20,3);
    else if (type === 'noise') shape = Array.from({length:24},(_,j)=>dot(4+3*j,20+v*(Math.sin(j*4)+Math.sin(j*1.3)),1.6)).join('');
    else {
      const curve = Array.from({length:73},(_,j)=>{
        const x = (j-36)/6;
        let y;
        if (type==='shape'||type==='scale') {
          const beta=type==='shape'?v:2, eta=type==='scale'?v:1693;
          y=35-30*Math.exp(-Math.pow(5000*j/72/eta,beta));
        } else if (type.startsWith('log')) y = 35-30/(1+Math.exp(-(type==='logOffset'?v+x*2:v*x)));
        else {
          const width = type==='mean'?6:3+12*t, center = type==='mean'?12+48*t:36;
          y = 37-99/width*Math.exp(-.5*((j-center)/width)**2);
        }
        return (j?'L':'M')+(j+2)+' '+y.toFixed(2);
      }).join('');
      shape = '<path d="'+curve+'" fill="none" stroke="currentColor" stroke-width="2.3"/>';
    }
    return '<path d="M2 '+(['spread','mean'].includes(type)?37:20)+'h72" stroke="currentColor" opacity=".35" stroke-dasharray="3 2"/>'+shape;
  }
  function change(input, n) {
    if (!Number.isFinite(n) || input.disabled) return;
    const before = input.value;
    input.value = n;
    if (before !== input.value) input.dispatchEvent(new Event('input',{bubbles:true}));
  }
  function labelOf(input) {
    const label=input.labels[0]?.cloneNode(true);
    label?.querySelectorAll('output,.lc-range').forEach(el=>el.remove());
    return input.getAttribute('aria-label') || label?.textContent.trim().replace(/\s+/g,' ') || 'Wartość';
  }
  function enhance(input) {
    if (controls.has(input)) return;
    const host = input.parentElement, type = previews[input.id];
    const label = labelOf(input);
    host.classList.add('lc-range-host');
    const wrap = document.createElement('span');
    wrap.className = 'lc-range';
    wrap.innerHTML = '<span class="lc-range-track"><i></i><input class="lc-range-value" type="text" inputmode="decimal" autocomplete="off"></span>'+
      (type?'<svg viewBox="0 0 76 40" aria-hidden="true"></svg>':'');
    const field = wrap.querySelector('input'), mini = wrap.querySelector('svg');
    input.before(wrap);
    wrap.firstChild.prepend(input);
    field.setAttribute('aria-label',label+' · wpisz wartość');
    if (['mean','offset','logOffset','scale'].includes(type)) wrap.style.color='var(--upwr-cat-bursztyn,#a86620)';
    if (['spread','slope','logSlope','shape'].includes(type)) wrap.style.color='var(--upwr-cat-niebo,#366f98)';
    const display = () => format(input.valueAsNumber);
    function refresh() {
      const min = +input.min, max = +(input.max||100), span = max-min || 1;
      const t = (input.valueAsNumber-min)/span, base = Math.max(0,Math.min(1,-min/span));
      for (const [k,v] of Object.entries({pos:t,base,lo:Math.min(t,base),hi:Math.max(t,base)}))
        wrap.style.setProperty('--'+k,100*v+'%');
      if (document.activeElement!==field) field.value=display();
      field.disabled=input.disabled;
      field.title='Od '+format(min)+' do '+format(max)+' · krok '+format(input.step||1);
      if (mini) mini.innerHTML=preview(type,input.valueAsNumber,t);
    }
    controls.set(input,refresh);
    input.addEventListener('input',refresh);
    input.addEventListener('change',refresh);
    const observer = new MutationObserver(refresh);
    observer.observe(input,{attributes:true,attributeFilter:['min','max','step','disabled','value']});
    const out=host.querySelector('output');
    if (out) observer.observe(out,{childList:true,characterData:true,subtree:true});
    field.onfocus=()=>field.select();
    field.oninput=e=>{
      e.stopPropagation();
      const raw=field.value.trim().replace(',','.').replace('−','-');
      if (raw) change(input,Number(raw));
    };
    field.onchange=e=>e.stopPropagation();
    field.onblur=()=>field.value=display();
    field.onkeydown=e=>{
      e.stopPropagation();
      if (e.key==='Enter'||e.key==='Escape') { e.preventDefault(); field.blur(); }
      if (e.key==='ArrowUp'||e.key==='ArrowDown') {
        e.preventDefault();
        change(input,input.valueAsNumber+(e.key==='ArrowUp'?1:-1)*Number(input.step||1));
        field.value=display();
      }
    };
    refresh();
  }
  function init(root) { root.querySelectorAll('input[type=range]').forEach(enhance); }
  function sync(input) { controls.get(input)?.(); }
  document.addEventListener('DOMContentLoaded',()=>init(document));
  window.lcSliders={init,sync,change,labelOf};
})();
