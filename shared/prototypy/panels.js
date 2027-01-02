// Po zbudowaniu strony zawartość rozdziałów jest jeszcze w template.
// Zapamiętujemy czysty HTML, zanim silniki scen zwiążą go z pierwszą klatką.
const source = document.currentScript;
const lecture = source.dataset.courseNumber;
const template = document.getElementById('lc-static-content');
if (!template || window.frameElement?.classList.contains('st-demo')) return;
const selector = '.lc-chapter .lc-figure-panel';
const panels = Array.from(template.content.querySelectorAll(selector));
const items = [];
for (const panel of panels) {
  const badge = panel.querySelector('.lc-figure-panel-badge');
  const label = badge?.textContent.trim();
  if (!label || label === 'Film' || panel.querySelector('video')) continue;
  const chapter = panel.closest('.lc-chapter');
  const title = panel.querySelector('.lc-figure-panel-title,.lc-stepper-title,h3,h4')?.textContent.trim() || '';
  // Nazwa ilustracji z figure_panel(art = ...); numer na plakietce nie ma tu znaczenia.
  const key = panel.dataset.lcArt || '';
  if (lecture === 'R09') {
    if (panel.querySelector('[data-proto="P27"]')) styleApollo(panel, 'B');
    else if (chapter.id === 'ch-top' && panel.querySelector('svg.f9p-svg[viewBox="0 0 800 90"] .f9p1-top')) warehouseStory(panel, 'B');
    panel.classList.add('st-approved-b');
    panel.dataset.design = 'B';
    const caption = panel.querySelector('.lc-figure-panel-title');
    const heading = document.createElement('div');
    heading.className = 'st-heading';
    heading.innerHTML = illustration(lecture, key, title, chapter.id, 'B');
    caption.before(heading);
    heading.append(caption);
    continue;
  }
  if (lecture.startsWith('R') && selectRiskPanel(panel,lecture,key,title,chapter.id,label)) continue;
  if (!lecture.startsWith('R')) {
    const point = reviewPoint(lecture,key,title);
    if (!point) {
      selectStatsPanel(panel,lecture,key,title,chapter.id,label);
      continue;
    }
    panel.dataset.review = point;
  }
  const model = panel.cloneNode(true);
  model.querySelector('.lc-figure-panel-badge').remove();
  model.classList.add('st-model');
  // Lokalne style wykładu bywają zadeklarowane tylko przy pierwszej scenie.
  // Wszystkie trafią do wspólnego arkusza po zamontowaniu rozdziałów.
  model.querySelectorAll('style').forEach(style=>style.remove());
  const svgData = lecture === '02' && scatterData[key];
  if (svgData) model.querySelector('img')?.remove();
  let anchor = panel;
  for (const variant of ['A','B']) {
    const host = document.createElement('div');
    host.className=panel.className;
    host.classList.add('st-preview');
    host.dataset.design = variant;
    const tag = badge.cloneNode(false);
    tag.removeAttribute('style');
    tag.textContent = 'Prototyp ' + variant + ' · ' + key;
    host.append(tag);
    const heading = document.createElement('div');
    heading.className = 'st-heading';
    heading.innerHTML = illustration(lecture, key, title, chapter.id, variant);
    const originalTitle = model.querySelector(':scope > .lc-figure-panel-title');
    if (originalTitle) {
      const caption = originalTitle.cloneNode(true);
      caption.querySelectorAll('[id]').forEach(node=>node.removeAttribute('id'));
      heading.append(caption);
      host.append(heading);
    }
    const slot = document.createElement('div');
    slot.className = 'st-slot';
    host.append(slot);
    anchor.after(host);
    anchor = host;
    const copy = model.cloneNode(true);
    copy.querySelector(':scope > .lc-figure-panel-title')?.remove();
    if (!originalTitle) {
      const header = copy.querySelector('.lc-stepper-head');
      if(header) header.prepend(heading.firstElementChild);
      else {
        const h=copy.querySelector(':scope > h4,:scope > h3');
        if(h) {
          h.before(heading);
          heading.append(h);
        } else {
          const caption=document.createElement('div');
          caption.className='lc-figure-panel-title';
          caption.textContent=label;
          heading.append(caption);
          host.prepend(heading);
        }
      }
    }
    if (svgData) copy.insertAdjacentHTML('afterbegin', scatterArt(key, svgData, variant));
    if (lecture === 'R01') styleChain(copy, variant);
    adaptLists(copy, variant, label);
    items.push({host, slot, variant, markup:copy.outerHTML, chapter:chapter.id, title:tag.textContent+' '+title});
  }
}

// Każda kopia ma własny dokument. Identyfikatory, sterowanie i stan losowań
// zostają lokalne. Te same zasoby z pliku HTML są współdzielone przez URL blob.
document.addEventListener('DOMContentLoaded', () => {
  if (!lecture.startsWith('R')) startStats();
  if (!items.length) return;
  const blob = (body,type) => URL.createObjectURL(new Blob([body], {type}));
  const sheets = new Set([...document.querySelectorAll('style:not(#st-prototype-theme)')].map(e=>e.textContent));
  sheets.add(document.getElementById('st-prototype-theme').textContent);
  const css = blob([...sheets].join('\n'), 'text/css');
  const js = [...document.scripts].filter(s => s !== source && !s.src &&
    (!s.type || s.type==='text/javascript') && !s.hasAttribute('data-lc-early') &&
    !s.closest('.lc-chapter') && !s.textContent.includes("getElementById('lc-static-content')"));
  const scriptTag = url=>'<script src="'+url+'"><'+'/script>';
  // Wariant --no-math korzysta z konfiguracji MathJax strony głównej.
  const math = [...document.scripts].filter(s=>s.type==='text/x-mathjax-config' ||
    (s.src && s.src.includes('MathJax.js'))).map(s=>s.outerHTML).join('');
  const scripts = js.map(s => {
    const url = blob(s.textContent, 'text/javascript');
    return scriptTag(url) + (s.textContent.includes('/echarts/') ?
      scriptTag(blob('('+configureCharts.toString()+')()', 'text/javascript')) : '');
  }).join('');
  const reveal = scriptTag(blob("const content=document.querySelector('main > template');content.replaceWith(content.content);", 'text/javascript'));
  const live = new Map();
  function theme(root) {
    for (const attr of ['data-lc-theme','data-lc-font-size']) {
      const value = document.documentElement.getAttribute(attr);
      if (value) root.setAttribute(attr,value);
      else root.removeAttribute(attr);
    }
  }
  new MutationObserver(() => {
    live.forEach((state, host) => {
      const root = state.frame.contentDocument?.documentElement;
      if (root) theme(root);
    });
  }).observe(document.documentElement,{attributes:true,attributeFilter:['data-lc-theme','data-lc-font-size']});

  function mount(item) {
    const {host,slot,chapter,variant,markup,title} = item;
    if (live.has(host)) return;
    const frame = document.createElement('iframe');
    frame.className = 'st-demo';
    frame.title = title;
    const state = {frame, used:false};
    live.set(host,state);
    const root = document.createElement('html');
    theme(root);
    const attrs = [...root.attributes].map(a=>a.name+'="'+a.value+'"').join(' ');
    frame.srcdoc = '<!doctype html><html lang="pl" data-lc-static="true" data-st="'+variant+'" '+attrs+'><head>'+
      '<meta charset="utf-8"><link rel="stylesheet" href="'+css+'">'+math+'</head><body>'+
      '<main id="lc-main" class="lc-main"><template><section class="lc-chapter lc-content-wrap" id="'+chapter+'" data-lc-chapter-content="true">'+
      markup+'</section></template></main>'+scripts+reveal+'</body></html>';
    frame.addEventListener('load', () => {
      const doc = frame.contentDocument;
      const model = doc?.querySelector('.st-model');
      if (!model || !frame.isConnected) return;
      bindFolds(doc);
      if(lecture==='00') drawStudent(doc,variant);
      if(!lecture.startsWith('R')) styleScenes(doc,variant);
      doc.addEventListener('click',event=>{
        const reference=event.target.closest('[data-lc-ref]');
        if(reference){
          const id=CSS.escape(reference.dataset.lcRef);
          const original=document.querySelector('[data-lc-ref="'+id+'"]');
          if(original){
            event.preventDefault();
            event.stopPropagation();
            original.click();
            return;
          }
        }
        const link=event.target.closest('a[href^="#"]');
        if(!link || !link.hash || doc.getElementById(link.hash.slice(1))) return;
        event.preventDefault();
        location.hash=link.hash;
      },true);
      doc.querySelectorAll('.lc-focus-btn').forEach(button=>button.remove());
      for (const type of ['pointerdown','keydown','input','change']) {
        doc.addEventListener(type,()=>{state.used=true;},{capture:true,once:true});
      }
      doc.addEventListener('keydown', e=>{
        if(e.key==='Escape') host.querySelector('.lc-focus-btn[aria-expanded="true"]')?.click();
      });
      const fit = () => {
        if (!frame.isConnected || !frame.clientWidth) return;
        const height = Math.ceil(model.getBoundingClientRect().height);
        if (!height) return;
        frame.style.height = height + 'px';
        slot.style.minHeight = height + 'px';
        host.classList.add('st-mounted');
      };
      state.resize = new ResizeObserver(fit);
      state.resize.observe(model);
      fit();
      frame.contentWindow.dispatchEvent(new frame.contentWindow.Event('resize'));
    });
    slot.append(frame);
  }

  const index = new Map(items.map(item=>[item.host,item]));
  const watch = new IntersectionObserver(entries=>{
    for (const entry of entries) {
      const item=index.get(entry.target);
      const state=live.get(entry.target);
      if (entry.isIntersecting) {
        clearTimeout(state?.timer);
        mount(item);
      } else if (state) {
        // Nie usuwaj po zmianie rozdziału rozpoczętej przez prowadzącego symulacji.
        state.timer=setTimeout(()=>{
          if(state.used || item.host.matches(':focus-within') || item.host.hasAttribute('popover')) return;
          state.resize?.disconnect();
          state.frame.remove();
          live.delete(item.host);
          item.host.classList.remove('st-mounted');
        },2500);
      }
    }
  },{rootMargin:'500px 0px'});
  items.forEach(item=>watch.observe(item.host));
});
