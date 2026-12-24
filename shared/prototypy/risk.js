Object.assign(motifs,{
  alarm:'<path fill="var(--sun)" d="M13 44L16 25C18 8 44 8 46 25L49 44Z"/><path d="M31 2V8M8 11L13 16M54 11L49 16M2 28H9M53 28H60M24 32Q24 22 30 22"/><rect x="7" y="43" width="48" height="9" rx="3" fill="var(--sea)"/>',
  fan:'<rect x="6" y="3" width="50" height="50" rx="6" fill="var(--paper)"/><circle cx="31" cy="28" r="21"/>'+
    [0,120,240].map(a=>'<path transform="rotate('+a+' 31 28)" fill="var(--sea)" d="M30 28C12 17 35 4 41 16Q44 21 30 28Z"/>').join('')+'<circle cx="31" cy="28" r="5" fill="var(--sun)"/>',
  temp:'<path fill="var(--paper)" d="M17 31V10a7 7 0 0 1 14 0V31a12 12 0 1 1-14 0Z"/><path d="M24 42V19" stroke="var(--sun)" stroke-width="6"/><circle cx="24" cy="41" r="7" fill="var(--sun)" stroke="none"/><path d="M38 10h12M38 17h7M38 24h12M38 31h7M38 38h12"/>',
  shield:'<path fill="var(--sea)" d="M31 3L55 12Q55 44 31 53Q7 44 7 12Z"/><path fill="var(--paper)" d="M31 10L48 17Q48 37 31 45Q14 37 14 17Z"/><path d="M21 27L29 34L41 20" stroke-width="4"/>',
  fire:'<path fill="var(--sun)" d="M25 51C9 48 3 28 17 18Q15 29 22 28Q33 15 26 3Q44 9 42 27Q48 24 48 16C61 38 47 55 25 51Z"/><path fill="var(--paper)" d="M25 51Q16 42 31 28Q31 35 37 38Q44 48 35 52Z"/>',
  boxes:'<path fill="var(--paper)" d="M3 30H29V52H3ZM33 30H59V52H33Z"/><path fill="var(--sun)" d="M18 5H44V27H18Z"/><path fill="var(--sea)" d="M27 5H35V15H27ZM12 30H20V40H12ZM42 30H50V40H42Z"/><path d="M9 46H15M39 46H45"/>',
  doors:[2,23,44].map((x,i)=>'<g transform="translate('+x+' 0)"><path fill="'+(i===1?'var(--sun)':'var(--paper)')+'" d="M0 50V9H16V50Z"/><path stroke-width="3" d="M11 31h1"/></g>').join(''),
  link:'<path stroke-width="6" stroke="var(--sea)" d="M20 24L12 32A10 10 0 0 0 26 46L34 38M42 32L50 24A10 10 0 0 0 36 10L28 18"/><path stroke-width="6" d="M22 37L40 19"/>'
});

function riskSubject(number,t){
  if (number !== 'R09') {
    const detail = [[/zawor|zawó/,'valve'],[/linie dźwigu|wytrzymałość/,'hook'],
      [/rejestr|kalendarz|dziennik|tablic|mianownik/,'register'],[/układ|szeregow|równoleg|redundanc|koherent|blokow/,'circuit'],
      [/odchylen|przedział|granica/,'interval'],[/obserwacja|kontrol[ai]|diagnoz/,'lens'],[/prawdopodobieństwo warunkowe|iloczyn/,'link'],
      [/palet|banan|dostaw/,'boxes'],[/hazard|weibull|kwantyl|ogon/,'curve']];
    const match = detail.find(([test])=>test.test(t));
    if(match) return match[1];
  }
  const special=[[/wentyl|chłodz/,'fan'],[/przegrz|temperatur|ciepl/,'temp'],[/pożar|ogień/,'fire'],
    [/bramk|drzwi/,'doors'],[/alarm|czuj|sygnał/,'alarm'],[/drzew|gałę|węz/,'tree'],
    [/raport|notatk|audyt|kontrol/,'survey'],[/próg|kryteri|porówn|decyzj|ranking/,'scale'],
    [/rozkład|gęstoś|krzyw/,'curve'],[/czas|termin|godzin|okres/,'clock'],[/prób|parti|wad/,'boxes']];
  return special.find(([test])=>test.test(t))?.[1] ||
    ['','shield','link','alarm','boxes','lens','temp','clock','fan','tree','scale'][Number(number.slice(1))];
}

// Zostawiamy oryginalne cele kliknięcia i podpisy schematu.
function styleChain(model,variant){
  const icons={hazard:'fire',exposure:'student',event:'alarm',consequence:'survey',safeguard:'shield'};
  model.querySelectorAll('.lc-chain-node').forEach((node,i)=>{
    const box=node.querySelector('rect');
    const x=+box.getAttribute('x')+ +box.getAttribute('width')/2;
    const y=+box.getAttribute('y');
    const a=variant==='A';
    box.setAttribute('rx',a?20:1);
    node.insertAdjacentHTML('beforeend','<g pointer-events="none" transform="translate('+x+' '+(y+14)+')" stroke="var(--ink)" stroke-linejoin="round" stroke-width="2.5" fill="none">'+
      (a?'<g transform="translate(-13 -12) scale(.43)">'+motifs[icons[node.dataset.key]||'shield']+'</g>':
      '<text font-size="15" font-weight="700" fill="currentColor" stroke="none" text-anchor="middle" y="6">0'+(i+1)+'</text>')+'</g>');
  });
}

// Schemat LC-34 na podstawie materiałów archiwalnych NASA.
const apolloLaunchPad = `<g aria-hidden="true">
  <defs>
    <clipPath id="lc34-coast"><rect width="800" height="318" rx="18"/></clipPath>
    <g id="lc34-truss">
      <path d="M0 0H43L0 34H43Z" fill="none" stroke="#ad4935" stroke-width="3"/>
      <path d="M-4 0H47" stroke="#71394a" stroke-width="4"/>
    </g>
    <path id="lc34-grass" d="M0 0Q-6-19-24-27L-7-21L-15-39L-2-26L2-49L6-26L19-38L13-20L29-26L11-9L7 0Z"/>
  </defs>
  <g clip-path="url(#lc34-coast)">
    <path fill="#d6edf0" d="M0 0H800V318H0Z"/>
    <circle cx="701" cy="79" r="54" fill="#ffce88"/>
    <path fill="#f3fbfd" d="M0 80Q22 59 50 68Q78 33 115 73L152 82H0ZM601 114Q627 97 651 105Q682 73 712 103Q750 95 772 114ZM301 157Q329 137 346 144Q372 117 399 145L447 157Z"/>
    <path d="M347 37q12-3 20 6 6-12 22-13m-4 35q9-2 16 6 8-11 20-10" fill="none" stroke="#37596e" stroke-width="3"/>
    <path fill="#609aa9" d="M0 204H800V318H0Z"/>
    <path stroke="#bce2e6" stroke-width="3" d="M0 217h117m180 3h83m29-6h60m178 7h65m16-9h72m-414 19h96m91 3h113"/>
    <path fill="#347789" d="M0 206L94 189L167 202L296 207L390 223L332 226L0 232ZM800 211L713 225L664 236H800Z"/>
    <path fill="#94b8a6" d="M0 232L210 229L336 239L541 246L800 230V318H0Z"/>
    <path fill="#f8e6bf" d="M0 254L179 233L380 244L286 263L537 318H362L190 274L0 301Z"/>
    <path fill="#cfa77e" d="M0 271L222 247L106 253ZM235 268L410 318H462Z"/>
    <g fill="#365475">
      <path d="M31 238V225H42Q47 205 78 205Q106 205 114 225H129V238Z"/>
      <path fill="#f7fcfc" d="M42 225Q47 205 78 205Q60 208 56 225ZM30 224H128V228H30Z"/>
      <path d="M336 239V218H384V239ZM361 218V184H364V218Z"/>
    </g>
    <ellipse cx="225" cy="252" rx="131" ry="7" fill="#37596e" opacity=".24"/>
    <g fill="#142842">
      <path d="M119 230H322V240H119ZM136 239H162V252H136ZM274 239H301V252H274Z"/>
      <path fill="#537595" d="M112 235H329V241H112Z"/>
      <path d="M242 228H293L285 216V123L278 109V82L271 66L269 32L267 14L264 32L263 66L255 82V109L248 123V216Z"/>
      <path fill="#fffdf3" d="M251 218V124L258 110V83L267 67L275 83V110L282 124V218Z"/>
      <path fill="#adcbd8" d="M267 67L275 83V110L282 124V218H271V124L269 110V83Z"/>
      <path d="M248 130H285V137H248ZM249 170H284V175H249ZM254 177H260V218H254ZM271 177H278V218H271ZM255 84H278V88H255Z"/>
      <path fill="#ee8941" d="M264 36H269V59H264Z"/>
      <path d="M146 229V40H191V229Z" fill="#98bfce"/>
      <path stroke="#d7633c" stroke-width="6" d="M146 229V40M189 229V40"/>
      <g transform="translate(146 44)">
        <use href="#lc34-truss"/><use href="#lc34-truss" y="34"/><use href="#lc34-truss" y="68"/>
        <use href="#lc34-truss" y="102"/><use href="#lc34-truss" y="136"/>
      </g>
      <path d="M137 35H200V45H137ZM154 35V22H184V35ZM139 212H196V229H139Z"/>
      <path d="M165 22V7M145 34V18M186 39H242V49H186M220 49V58" stroke="#142842" stroke-width="3" fill="none"/>
      <path d="M185 77H257V89H185ZM186 113H248V120H186ZM188 154H248V161H188Z" fill="#b84e34"/>
      <path stroke="#ffce88" stroke-width="2" fill="none" d="M190 78l10 9 10-9 10 9 10-9 10 9 10-9"/>
    </g>
    <path d="M0 270Q57 248 133 278L255 318H0ZM483 318Q602 277 677 283L800 249V318Z" fill="#347789"/>
    <g fill="#214d5f">
      <use href="#lc34-grass" transform="translate(38 288) scale(1.3)"/>
      <use href="#lc34-grass" transform="translate(101 303) scale(.8)"/>
      <use href="#lc34-grass" transform="translate(758 291) scale(1.45)"/>
      <use href="#lc34-grass" transform="translate(702 298) scale(.85)"/>
      <path d="M0 289Q57 259 170 318H0ZM536 318Q722 289 800 268V318Z"/>
    </g>
    <path d="M278 80L371 97H502" stroke="#365475" stroke-width="1.8" stroke-dasharray="5 5" fill="none"/>
    <circle cx="268" cy="79" r="12" fill="none" stroke="#ad4935" stroke-width="2"/>
    <circle cx="567" cy="90" r="63" fill="#f7fcfc" stroke="#365475" stroke-width="2"/>
    <path d="M0 285H253L270 318H0Z" fill="#142842"/>
    <text x="17" y="307" style="fill:#fffdf3;font:600 15px var(--upwr-sans)">LC-34 · Cape Kennedy, Floryda</text>
  </g>
</g>`;

// Wprowadzenie do drzewa błędów. Rysunki są częścią właściwych kadrów,
// więc przed drugim krokiem nie widać żadnego z czterech warunków.
function styleApollo(model,variant){
  const a=variant==='A';
  const scene=model.querySelector('[data-proto="P27"] [data-scene="kadry"]');
  if(!scene) return;
  const config=JSON.parse(scene.dataset.config);
  const capsule='<g fill="var(--paper)" stroke="var(--ink)" stroke-width="2" stroke-linejoin="round">'+
    '<path d="M-54 32L-15 -25H15L54 32Q0 41 -54 32Z"/>'+
    '<path fill="var(--sea)" d="M-54 32Q0 41 54 32L52 39Q0 49 -52 39ZM-15 -25V-32H15V-25Z"/>'+
    '<path stroke-width="1" d="M-38 10Q0 15 38 10M-27 31L-8 -25M27 31L8 -25"/>'+
    (a?'<rect x="-12" y="-9" width="24" height="37" rx="6" fill="var(--paper)"/><circle cy="1" r="6" fill="var(--sea)"/>':
    '<path d="M-44 27L-10 -19H10L44 27Z" fill="var(--wash)"/><path d="M-23 13L-16 21H15L24 12M-16 21V27M15 21V27"/>')+
    '<path d="M-38 18h6M32 18h6M-43 25h6M37 25h6"/></g>';
  const signs=[
    '<circle cx="10" cy="13" r="7"/><circle cx="22" cy="13" r="7"/>',
    '<path fill="var(--sun)" d="M20 0L6 15H15L11 26L26 10H17Z"/>',
    '<path d="M3 19L16 25L30 19M3 13L16 19L30 13M3 7L16 1L30 7L16 13Z"/>',
    '<rect x="4" y="2" width="23" height="22" rx="5"/><path d="M9 14H22M14 9L9 14L14 19"/>'
  ];
  config.frames.forEach(frame=>{
    const container=document.createElement('template');
    container.innerHTML=frame.svg;
    const svg=container.content.querySelector('svg');
    if(!svg?.querySelector('.f9p27-top')) return;
    const cards=[...svg.querySelectorAll('rect.f9p-paper')];
    if(!cards.length){
      // W B pierwszy kadr pokazuje stanowisko i zbliżenie kapsuły obok.
      if (!a) {
        const caption = document.createElementNS(svg.namespaceURI, 'g');
        caption.setAttribute('transform', 'translate(167 35)');
        caption.append(...svg.children);
        svg.append(caption);
        svg.setAttribute('aria-label', 'Stanowisko LC-34 na przylądku Cape Kennedy. Saturn IB stoi na wyrzutni obok wieży obsługowej. Po prawej zbliżenie kapsuły Apollo 1.');
      }
      const capsulePosition = a ? '400 65' : '567 85';
      svg.insertAdjacentHTML('afterbegin', '<g data-art-slot="pad"><g>'+ (a ? '' : apolloLaunchPad) +
        '<g transform="translate('+capsulePosition+')">'+capsule+'</g></g></g>');
      frame.svg=svg.outerHTML;
      return;
    }
    const coords=[[304,50],[464,50],[304,244],[464,244]];
    cards.forEach((card,i)=>{
      const [x,y]=coords[i];
      card.setAttribute('rx',a?14:1);
      svg.insertAdjacentHTML('beforeend','<g transform="translate('+x+' '+y+')" stroke="var(--ink)" stroke-width="2" fill="none" stroke-linejoin="round">'+signs[i]+'</g>');
    });
    frame.svg=svg.outerHTML;
  });
  scene.dataset.config=JSON.stringify(config);
}

// Retrospekcja z protokołu innej firmy. Przyczyny poznamy później.
function warehouseStory(panel, variant) {
  const scene = panel.querySelector('svg.f9p-svg:has(.f9p1-top)');
  if (!scene || scene.getAttribute('viewBox') !== '0 0 800 90') return;
  const comic = variant === 'B';
  const fire = `<path fill="#d33e29" d="M0 0Q-42-13-34-66Q-29-45-18-43C-30-86 8-86-3-129Q32-101 20-67Q36-72 38-92Q61-24 23 0Z"/>
    <path fill="#ff882e" d="M-9 0Q-33-19-24-48L-13-29Q-15-57 8-90Q6-60 24-44L32-60Q46-22 16 0Z"/>
    <path fill="#ffe38b" d="M-6 0Q-14-17 1-43L6-23L17-38Q26-15 12 0Z"/>`;
  const flames = (x,y,k) => `<g transform="translate(${x} ${y}) scale(${k})">${fire}</g>`;
  const bays = [37,140,243].map(x=>`<g transform="translate(${x} 182)">
    <path fill="#24344a" d="M0 0H82V77H0Z"/>
    <path fill="#627789" d="M3 3H79V22H3Z"/>
    <path stroke="#33485c" stroke-width="2" d="M3 9H79M3 16H79"/>
    ${flames(27,76,.41)}${flames(53,76,.32)}
  </g>`).join('');
  const manager = `<g transform="translate(516 190)">
    <path fill="#142842" d="M-42 130L-34 45L-80 17L-130 1L-122-21L-68-10L-17 5L25 3C56 10 69 37 74 64C77 85 66 96 53 94L53 130Z"/>
    <path fill="#385877" d="M-116-16L-68-6L-27 8L-37 25L-80 5L-120-5Z"/>
    <path fill="#f2aa74" d="M-127-18L-144-28L-175-33Q-182-31-177-26L-150-18L-151-13Q-151-2-130-4Z"/>
    <path fill="#ffb535" d="M-40 9L-17 1L2 36L24 0L45 8L53 130H-49Z"/>
    <path fill="none" stroke="#fff4cc" stroke-width="10" d="M-29 6L-22 74M35 5L29 74M-46 77H49M-48 103H51"/>
    <path fill="#172f47" d="M-18 2L1 36L25 1L17-14H-13ZM-3 32H5V130H-3Z"/>
    <path fill="#ce7853" d="M-15-24H16V2L1 18L-15 2Z"/>
    <path fill="#f7b77f" d="M-33-55Q-41-39-38-31L-48-18L-37-15L-36 0Q-12 6 8-8L20-32L19-55Z"/>
    <path fill="#142842" d="M-2-48L8-32L13-15Q26-18 27-51ZM-35-5Q-35-22-20-15L-17-4Z"/>
    <path fill="#fffdf3" d="M-32-12L-21-11L-22-9L-32-10Z"/>
    <circle cx="7" cy="-26" r="7" fill="#f7b77f"/>
    <path stroke="#142842" stroke-width="3" stroke-linecap="round" d="M-33-35L-21-39M-30-29V-27"/>
    <path fill="#ffba32" d="M-39-51Q-35-83-6-82Q24-81 29-51L34-43H-54Q-58-48-39-51"/>
    <path fill="#e4772f" d="M-53-47H32V-41H-53ZM-9-82Q7-72 8-51H16Q12-76-9-82"/>
    <path fill="#fff1a7" d="M-32-55Q-29-73-14-75Q-24-67-25-55Z"/>
    <path fill="#385877" d="M35 21L68 55C83 71 74 94 57 94Q46 94 38 82L14 40Z"/>
    <path fill="#f7b77f" d="M20 31L-6 7L-29 8Q-35 5-30 2L-15-2L-6-12L-11-25Q-8-30-4-26L8-14L10-3L33 17Z"/>
    <path fill="#142842" d="M10 31L30 11L43 24L21 45Z"/>
    <path fill="none" stroke="#ffce88" stroke-width="3" stroke-linecap="round" d="M-80-21L-60-18M-74-37L-58-27M-77-4L-68-9"/>
  </g>`;
  const report = `<g transform="translate(${comic ? 607 : 593} ${comic ? 0 : 210})">
    <path fill="#fffdf3" d="M0 0H207V${comic ? 318 : 108}H0Z"/>
    <g transform="translate(17 ${comic ? 68 : 15})" style="fill:#142842">
      <text y="15" style="fill:#365475;font:600 13px var(--upwr-mono)">PROTOKÓŁ NR 1</text>
      <text y="36" style="fill:#365475;font:14px var(--upwr-mono)">godz. 03:40</text>
      <path d="M0 48H160" stroke="#9eb4bb"/>
      <text y="77" style="fill:#8c302c;font:bold 20px var(--upwr-sans)">Hala spłonęła</text>
      ${comic ? '<path stroke="#c3d1d1" stroke-width="2" d="M0 106H158M0 124H148M0 142H157M0 160H96"/>' : ''}
    </g>
  </g>`;
  scene.setAttribute('viewBox','0 0 800 318');
  scene.setAttribute('aria-label','Płonie magazyn innej firmy. Kierownik woła „Pożar! Wszyscy na zewnątrz!”. Protokół nr 1, godz. 03:40. Hala spłonęła.');
  scene.innerHTML = `<defs><clipPath id="warehouse-frame"><rect width="800" height="318" rx="16"/></clipPath></defs>
    <g clip-path="url(#warehouse-frame)">
      <g data-art-slot="warehouse"><g>
      <path fill="#203653" d="M0 0H800V318H0Z"/>
      <circle cx="61" cy="49" r="24" fill="#fff0bd"/>
      <path fill="#42647b" d="M0 112L104 81L301 131L477 98L800 122V285H0Z"/>
      <path fill="#609aa9" d="M0 186L158 123L454 193L800 137V280H0Z"/>
      <path fill="#152943" d="M0 252H800V318H0Z"/>
      <path fill="#0f2239" d="M70 120Q28 90 91 71Q61 34 134 39Q121 11 159 0H390Q337 8 351 33Q322 26 301 59Q365 82 310 134Z"/>
      <path fill="#4a5368" d="M108 112Q67 72 147 67Q136 33 202 33Q191 9 250 0H319Q255 13 277 42Q226 43 244 91Z"/>
      ${flames(115,155,.63)}${flames(176,143,1)}${flames(239,149,.68)}${flames(300,164,.57)}
      <path fill="#9c574c" d="M0 151L180 103L356 150V260H0Z"/>
      <path fill="#e9a462" d="M0 156L180 111L353 155V261H0Z"/>
      <path fill="#813d38" d="M355 151L429 171V258L355 261Z"/>
      <path stroke="#142842" stroke-width="10" fill="none" d="M-8 157L180 105L356 152L431 170"/>
      <path fill="#bd6747" d="M0 166H354V173H0ZM0 248H355V260H0Z"/>
      <path d="M137 142H220V155H137Z" fill="#743c3c"/>
      <path d="M146 148H210" stroke="#ffce88" stroke-width="3" stroke-dasharray="9 3"/>
      ${bays}
      <path fill="#b85b39" opacity=".6" d="M37 261H119L63 285H0ZM140 261H222L238 293H105ZM243 261H325L399 283H270Z"/>
      <path d="M0 295L114 291M243 302L338 295M143 277H188" stroke="#f59c4c" stroke-width="3"/>
      <path d="M79 70l5-8m159-27l3-7m70 56l7-9m-196 7l4-6m84-13l3-6" stroke="#ffb535" stroke-width="3"/>
      ${manager}
      <path d="M353 19H566Q585 19 585 38V78Q585 96 565 96H464L451 137L439 96H353Q334 96 334 78V38Q334 19 353 19Z" fill="#fffdf3" stroke="#142842" stroke-width="3"/>
      <text x="460" y="51" text-anchor="middle" style="fill:#9d3424;font:800 24px var(--upwr-sans)">Pożar!</text>
      <text x="460" y="77" text-anchor="middle" style="fill:#142842;font:700 18px var(--upwr-sans)">Wszyscy na zewnątrz!</text>
      </g></g>${report}
    </g>`;
}
