(() => {
  const $=s=>document.querySelector(s);
  const themes={face:'Popiersia i mimika',body:'Sylwetki',bus:'Przystanek',pad:'Apollo 1',warehouse:'Pożar magazynu',ice:'Pingwiny',fan:'Wentylator i ikona'};
  const names={A:'Obecny wzornik',B:'Retro Scientific',C:'Editorial Illustration',D:'Ligne Claire',E:'Pixel Art',F:'Izometryczne RPG',G:'JRPG 16-bit'};
  const notes={
    A:'Elementy z aktualnych bibliotek ilustracji wykładów, zestawione w jednym formacie.',
    B:'Plakat naukowy. Ograniczona paleta druku, ostre podziały światła i cienia, raster i ciepły papier.',
    C:'Ilustracja prasowa. Płynne linie, wyolbrzymione gesty i swobodne proporcje.',
    D:'Komiks europejski. Cienki kontur, pastelowe płaszczyzny i czytelne detale.',
    E:'Pixel art. Widok z boku na planszę 400 × 160. Małe postacie w otoczeniu i osobne portrety przy wyborze bohatera.',
    F:'Widok izometryczny 2:1. Przygaszone barwy, metal i kamień, światło latarni oraz małe postacie w przestrzeni.',
    G:'Widok z góry na mapę 320 × 128. Kolorowe postacie drużyny i portrety dialogowe.'
  };
  const button=(label,action)=>{const b=document.createElement('button');b.textContent=label;b.onclick=action;return b};
  const dialog=$('dialog');
  let serial=0,scene='face',mode='all',current='A',mood='mix';
  function texture(){
    const c=document.createElement('canvas');c.width=c.height=160;
    const ctx=c.getContext('2d'),im=ctx.createImageData(160,160);
    let seed=8;
    for(let i=0;i<im.data.length;i+=4){
      seed=seed*16807%2147483647;
      im.data.set([55,39,68,seed%180],i);
    }
    ctx.putImageData(im,0,0);
    document.documentElement.style.setProperty('--texture','url('+c.toDataURL()+')');
  }
  texture();
  function pixelate(holder,width){
    const vector=holder.querySelector('svg');
    const walker=vector.querySelector('[data-walk]');
    if(walker)walker.remove();
    const words=[...vector.querySelectorAll('text')];
    words.forEach(t=>{
      const transforms=[];
      for(let node=t.parentElement;node!==vector;node=node.parentElement){
        if(node.hasAttribute('transform')) transforms.unshift(node.getAttribute('transform'));
      }
      t.setAttribute('transform',transforms.join(' '));
      t.remove();
    });
    const img=new Image();
    img.onload=()=>{
      const raster=document.createElement('canvas');raster.width=width;raster.height=width*2/5;
      const ctx=raster.getContext('2d');ctx.imageSmoothingEnabled=false;
      ctx.drawImage(img,0,0,raster.width,raster.height);
      holder.replaceChildren(raster);
      if(words.length||walker){
        vector.replaceChildren(...words);
        vector.style.cssText='position:absolute;inset:0';
        if(walker)vector.append(walker);
        holder.append(vector);
      }
    };
    img.src='data:image/svg+xml;charset=utf-8,'+encodeURIComponent(new XMLSerializer().serializeToString(vector));
  }
  function picture(key,id){
    const h=document.createElement('span');h.className='picture '+key;
    h.innerHTML=compareArt(key,id,mood,'p'+(++serial));
    h.setAttribute('aria-hidden','true');
    if(key==='E'||key==='G')pixelate(h,key==='G'?320:400);
    return h;
  }
  function tabs(where,options,active,choose){
    const parent=$(where);
    if(!parent.childElementCount)for(const [id,title] of Object.entries(options)){
      const b=button(title,()=>choose(id));
      b.dataset.id=id;b.title=names[id]||title;parent.append(b);
    }
    for(const child of parent.children)child.setAttribute('aria-pressed',child.dataset.id===active);
  }
  const sets={all:'ABCDEFG',short:'BEFG',new:'FG'};
  function update(){
    const page=new URLSearchParams({temat:scene,styl:mode,mimika:mood});
    history.replaceState(null,'','#'+page);
    tabs('nav',themes,scene,id=>{scene=id;if(!sets[mode])mode='all';update()});
    tabs('#styles',{all:'Wszystkie',short:'B + E + F + G',new:'F + G',...Object.fromEntries(Object.keys(names).map(k=>[k,k]))},mode,id=>{mode=id;update()});
    $('#styleName').textContent=names[mode]||'';
    $('label').hidden=sets[mode]&&scene!=='face';
    $('#expression').value=mood;
    const root=$('#cards');root.className=mode;root.replaceChildren();
    function card(key,id){
      const b=button('',()=>{current=key;$('#subject').value=id;large();dialog.showModal()});
      b.className='card';
      b.innerHTML='<span class="caption"><b>'+key+'</b><strong>'+(sets[mode]?names[key]:themes[id])+'</strong><i aria-hidden="true">⤢</i></span>';
      b.append(picture(key,id));root.append(b);
    }
    if(sets[mode])[...sets[mode]].forEach(key=>card(key,scene));
    else [scene,...Object.keys(themes).filter(id=>id!==scene)].forEach(id=>card(mode,id));
  }
  function large(){
    const id=$('#subject').value;
    $('#heading').textContent=current+' · '+names[current]+' / '+themes[id];
    $('#big').replaceChildren(picture(current,id));
    $('#info').textContent=notes[current];
    tabs('#keys',names,current,key=>{current=key;large()});
  }
  for(const [id,name] of Object.entries(themes))$('#subject').add(new Option(name,id));
  $('#subject').onchange=large;
  $('#exit').onclick=()=>dialog.close();
  dialog.onclick=e=>{const bounds=dialog.getBoundingClientRect();
    if(e.target===dialog&&(e.clientX<bounds.left||e.clientX>bounds.right||e.clientY<bounds.top||e.clientY>bounds.bottom))dialog.close()};
  dialog.onkeydown=e=>{
    if(e.target.tagName==='SELECT'||!e.key.startsWith('Arrow'))return;
    e.preventDefault();
    const step=(obj,key,delta)=>{const a=Object.keys(obj);return a[(a.indexOf(key)+delta+a.length)%a.length]};
    if(['ArrowRight','ArrowLeft'].includes(e.key))current=step(names,current,e.key==='ArrowRight'?1:-1);
    else $('#subject').value=step(themes,$('#subject').value,e.key==='ArrowDown'?1:-1);
    large();
  };
  $('#expression').onchange=e=>{mood=e.target.value;update()};
  $('#link').onclick=async()=>{
    try{await navigator.clipboard.writeText(location.href);$('#link').textContent='Link skopiowany';setTimeout(()=>$('#link').textContent='Kopiuj link do widoku',1800)}
    catch{prompt('Link do widoku',location.href)}
  };
  function load(){
    const params=new URLSearchParams(location.hash.slice(1));
    scene=Object.keys(themes).includes(params.get('temat'))?params.get('temat'):'face';
    mode=Object.keys({...sets,...names}).includes(params.get('styl'))?params.get('styl'):'all';
    mood=['smile','speaking','worried'].includes(params.get('mimika'))?params.get('mimika'):'mix';
    update();
  }
  window.addEventListener('hashchange',load);load();
})();
