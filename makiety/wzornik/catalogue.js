(() => {
  const $ = sel => document.querySelector(sel);
  const items = [];
  const art = 'statystyka/R/story_art.js';
  const base = 'shared/lc_story.R';
  const proto = 'shared/prototypy/';
  const groups = {
    popiersia:['Popiersia','W zbliżeniu zachowaj proporcje głowy i kołnierza. Dłoń i rękaw dopasuj do gestu.'],
    mimika:['Mimika','Porównuj ułożenie brwi, oczu i ust. Zmieniaj emocję wtedy, gdy bohater poznaje nową informację.'],
    sylwetki:['Sylwetki','W jednej scenie ustaw stopy na wspólnej linii i porównaj wzrost postaci z otoczeniem.'],
    tla:['Tła','Zacznij od miejsca akcji. Na dalszym planie ogranicz kontrast i zostaw przestrzeń dla bohaterów.'],
    detale:['Rekwizyty','Pojedyncze elementy do składania ilustracji.'],
    ikony:['Ikony','Małe znaki do schematów i nagłówków. Wykorzystuj ten sam znak dla tego samego obiektu.'],
    sceny:['Sceny','Porównaj gotowy kadr z jego elementami. Szczegóły pomagają rozpoznać miejsce i sytuację.'],
    paleta:['Paleta','Kolory ilustracji z rs_col. Otwórz próbkę, aby zobaczyć nazwę w R i skopiować kod HEX.']
  };
  const svg = (view, body) => '<svg viewBox="'+view+'">'+body+'</svg>';
  function draw(fn){
    const g=document.createElementNS('http://www.w3.org/2000/svg','g');
    fn(g);
    return g.innerHTML;
  }
  function add(group,name,body,code,note='',source=art){
    items.push({group,name,body,code,note,source});
  }
  function profile(opts){
    add('popiersia',opts[0],svg('-105 -108 204 231',lcStory.profile(0,0,1,opts[1])),
      'lcStory.profile(0, 0, 1, '+JSON.stringify(opts[1],null,2)+')','Początek układu leży na kołnierzu. Ujemna skala odwraca profil w poziomie.');
  }
  [
    ['Studentka',{bun:true,coat:'#b74d39',shade:'#772f39',hair:'#492935',mood:'smile'}],
    ['Rozmówca',{coat:'#39798a',shade:'#204855',hair:'#763e2e',mood:'listening'}],
    ['Badaczka',{bun:true,glasses:true,coat:'#fffdf3',shade:'#90b4c1',hair:'#492935',mood:'focused'}],
    ['Policjant',{hat:'patrol',coat:'#375780',mood:'speaking'}],
    ['Pracownik w kasku',{hat:'hard',coat:'#d98c37',shade:'#924635',skin:'#de986a',mood:'worried'}],
    ['Gondolier',{hat:'straw',coat:'#fffdf3',shade:'#adcbd8',mood:'calm'}]
  ].forEach(profile);
  for(const [role,name] of Object.entries({student:'Student',phone:'Rozmowa',survey:'Ankieter',patrol:'Patrol',weigh:'Pomiar',friend:'Koleżanka'})){
    add('sylwetki',name,svg('-42 -111 84 118',draw(g=>lcStory.actor(g,0,0,1,role))),
      'lcStory.actor(g, 0, 0, 1, "'+role+'")','g to grupa SVG. Punkt odniesienia znajduje się między stopami.');
  }
  for(const a of catalogue.assets) add(a.group,a.name,svg(a.view,a.body),a.code,a.note,base);
  const scene=(group,name,height,fn,args=[])=>add(group,name,svg('0 0 640 '+height,
    draw(g=>lcStory[fn](g,...args))),'lcStory.'+fn+'(g'+args.map(a=>', '+a).join('')+')','g to grupa SVG w kadrze o szerokości 640 jednostek.');
  scene('tla','Miasto',180,'town');
  scene('tla','Korytarz uczelni',160,'room',[0,160]);
  add('detale','Autobus miejski',svg('-8 -6 424 140',lcStory.bus()),'lcStory.bus()','Trzy osie i dwie pary drzwi. Koła dotykają jezdni na wysokości 126 jednostek.');
  const icons={tea:'Herbata',phone:'Telefon',dice:'Kostka',school:'Szkoła',penguin:'Pingwin',ship:'Statek',plant:'Roślina',clock:'Zegar',survey:'Ankieta',lens:'Lupa',scale:'Waga',tree:'Drzewo',interval:'Przedział',curve:'Rozkład',alarm:'Alarm',fan:'Wentylator',temp:'Temperatura',shield:'Ochrona',fire:'Ogień',boxes:'Paczki',doors:'Bramki',link:'Połączenie'};
  const riskIcons = new Set(['alarm','fan','temp','shield','fire','boxes','doors','link']);
  for(const [key,name] of Object.entries(icons)){
    if(!motifs[key])continue;
    add('ikony',name,svg('-3 -4 68 64','<g stroke="var(--ink)" stroke-width="2.1" stroke-linecap="round" stroke-linejoin="round" fill="none">'+motifs[key]+'</g>'),
      'motifs.'+key,'Symbol w kolorach wzornika. W wykładzie korzysta z kolorów motywu.',proto+(riskIcons.has(key)?'risk.js':'art.js'));
  }
  const firePanel=document.createElement('div');
  firePanel.innerHTML='<svg class="f9p-svg" viewBox="0 0 800 90"><g class="f9p1-top"></g></svg>';
  warehouseStory(firePanel,'B');
  // Odtwarzamy samą ilustrację z pierwszego kadru, bez karty tekstowej.
  const pad=document.createElement('div');
  pad.innerHTML='<div data-proto="P27"><div data-scene="kadry"></div></div>';
  const frames=pad.querySelector('[data-scene]');
  frames.dataset.config=JSON.stringify({frames:[{svg:svg('0 0 800 318','<g class="f9p27-top"></g>')}]});
  styleApollo(pad,'B');
  add('sceny','Apollo 1',JSON.parse(frames.dataset.config).frames[0].svg,'styleApollo(panel, "B")','Analiza ryzyka 09. Układ planów prowadzi wzrok od roślinności do rakiety i linii brzegowej.',proto+'risk.js');
  add('sceny','Pożar magazynu',firePanel.innerHTML,'warehouseStory(panel, "B")','Analiza ryzyka 09. Gest kierownika łączy miejsce zdarzenia z jego reakcją. Funkcja wymaga panelu z wykładu.',proto+'risk.js');
  scene('sceny','Po egzaminie',146,'exam');
  scene('sceny','Kontrola drogowa',133,'patrol');
  for(const [chapter,name] of [['ch4','Pingwiny na lodzie'],['ch3','Grupa znajomych'],['ch2','Szkoła'],['ch6','Hotel']]){
    add('sceny',name,statsPanorama('09',chapter.slice(2)+'.1',chapter),
      'statsPanorama("09", "'+chapter.slice(2)+'.1", "'+chapter+'")','Winieta ze statystyki. Zachowaj proporcje kadru 840 × 144.',proto+'panoramas.js');
  }
  const names='Granat|Atrament|Stal|Lód|Morze|Turkus|Głębia|Zieleń|Piasek|Ziemia|Niebo|Biel|Krem|Słońce|Rdza|Cegła'.split('|');
  Object.entries(catalogue.palette).forEach(([key,hex],i)=>add('paleta',names[i]+' · '+hex,
    svg('0 0 140 70','<rect width="140" height="70" fill="'+hex+'"/>'),hex,'rs_col$'+key,base));
  const select=$('#mood');
  for(const [key,label] of Object.entries(catalogue.moods))select.add(new Option(label,key));
  select.value='smile';
  let direction=1;
  function paintPortrait(){
    const face=catalogue.assets.find(a=>a.group==='mimika'&&a.name===catalogue.moods[select.value]);
    $('#portrait').innerHTML=svg('0 0 420 252',lcStory.at(-247,0,1.4,draw(g=>lcStory.town(g)))+
      lcStory.at(215,136,direction*1.52,face.body));
    $('#portrait svg').setAttribute('aria-label',face.name);
  }
  select.onchange=paintPortrait;
  $('#flip').onclick=()=>{direction*=-1;paintPortrait()};
  paintPortrait();
  const dialog=$('dialog');
  $('#close').onclick=()=>dialog.close();
  const normal=s=>s.toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g,'').replaceAll('ł','l');
  function openItem(item){
    $('#name').textContent=item.name;
    $('#note').textContent=item.note;
    $('#source').textContent=item.source;
    $('code').textContent=item.code;
    $('#status').textContent='';
    const styles=getComputedStyle(document.documentElement);
    const markup=item.body.replace(/var\((--[\w-]+)\)/g,(_,key)=>styles.getPropertyValue(key).trim());
    $('#preview').innerHTML=markup;
    const picture=$('#preview svg');
    picture.setAttribute('aria-label',item.name);
    picture.setAttribute('role','img');
    // Identyfikatory masek w powiększeniu nie mogą wskazywać na miniaturę.
    for(const node of picture.querySelectorAll('[id]')){
      const id=node.id;
      node.id='preview-'+id;
      for(const ref of picture.querySelectorAll('[href],[clip-path]')){
        for(const attr of ['href','clip-path'])if(ref.hasAttribute(attr))
          ref.setAttribute(attr,ref.getAttribute(attr).replace('#'+id,'#'+node.id));
      }
    }
    const [, , width, height]=picture.getAttribute('viewBox').split(/\s+/);
    picture.setAttribute('width',width);
    picture.setAttribute('height',height);
    const xml=new XMLSerializer().serializeToString(picture);
    $('#save').href=URL.createObjectURL(new Blob([xml],{type:'image/svg+xml'}));
    $('#save').download=normal(item.name).replace(/[^a-z0-9]+/g,'-')+'.svg';
    $('#copy').textContent=item.group==='paleta'?'Kopiuj HEX':'Kopiuj kod';
    dialog.showModal();
  }
  dialog.onclose=()=>{URL.revokeObjectURL($('#save').href);$('#preview').replaceChildren()};
  $('#copy').onclick=async()=>{
    try{await navigator.clipboard.writeText($('code').textContent);$('#status').textContent='Skopiowano'}
    catch{const range=document.createRange();range.selectNodeContents($('code'));getSelection().removeAllRanges();getSelection().addRange(range);$('#status').textContent='Zaznaczono kod do skopiowania'}
  };
  let active='wszystko';
  const query=$('input');
  for(const [key,[title]] of Object.entries({wszystko:['Wszystko'],...groups})){
    const btn=document.createElement('button');
    btn.textContent=title;
    btn.dataset.group=key;
    btn.onclick=()=>{active=key;query.value='';render();window.scrollTo(0,$('.top').getBoundingClientRect().bottom+window.scrollY+12)};
    $('nav').append(btn);
  }
  function render(){
    const root=$('#groups');
    root.replaceChildren();
    for(const btn of document.querySelectorAll('nav button'))btn.setAttribute('aria-pressed',btn.dataset.group===active);
    for(const [key,[title,description]] of Object.entries(groups)){
      if(active!=='wszystko'&&active!==key)continue;
      const matches=items.filter(a=>a.group===key&&normal([a.name,a.code,title,a.note].join(' ')).includes(normal(query.value.trim())));
      if(!matches.length)continue;
      const section=document.createElement('section');
      section.id=key;
      section.innerHTML='<h2>'+title+' <small>'+matches.length+'</small></h2><p>'+description+'</p><div class="grid"></div>';
      const grid=section.querySelector('.grid');
      if(['sceny','tla'].includes(key))grid.classList.add('wide');
      for(const item of matches){
        const button=document.createElement('button');
        button.className='tile';
        button.innerHTML='<div class="plate" aria-hidden="true">'+item.body+'</div><span>'+item.name+'</span>';
        button.onclick=()=>openItem(item);
        grid.append(button);
      }
      root.append(section);
    }
    if(!root.childElementCount)root.innerHTML='<section>Brak wyników. Spróbuj krótszej nazwy.</section>';
  }
  query.oninput=()=>{active='wszystko';render()};
  render();
})();
