Object.assign(motifs,{
  valve:'<path fill="var(--sea)" d="M5 23L57 49V23L5 49Z"/><path d="M31 36V14M15 14H47" stroke-width="4"/><circle cx="31" cy="14" r="10" stroke="var(--sun)" stroke-width="4"/>',
  register:'<rect x="5" y="9" width="52" height="41" rx="4" fill="var(--paper)"/><path d="M5 21H57M17 4V14M44 4V14M14 30H46M14 40H36"/><circle fill="var(--sun)" cx="46" cy="40" r="5"/>',
  circuit:'<path d="M1 28H14V10H45V46H14V28M45 28H61"/><path fill="var(--sea)" d="M21 3H38V17H21Z"/><path fill="var(--sun)" d="M21 39H38V53H21Z"/>',
  hook:'<path fill="var(--sun)" d="M17 7H45V22L37 30H25L17 22Z"/><path d="M31 30V36A9 9 0 1 1 22 45M24 7V0M38 7V0M25 21L31 13M34 21L40 13" stroke-width="3"/>'
});
// Dopasowanie po tytule, bo etykiety takie jak „Scena” powtarzają się w rozdziale.
function selectRiskPanel(panel,number,key,title,chapter,label) {
  // W 10 wybór oprawy nie rozstrzyga o kolejności ani wersji ćwiczenia.
  if (number==='R10' && /^P(?:6[AB]|11[AB]|13[AB]|18[AB]) ·/.test(key)) panel.dataset.review = key;
  panel.classList.add('st-approved-b');
  panel.dataset.design = 'B';
  const caption = panel.querySelector('.lc-figure-panel-title');
  if (caption) {
    const heading = document.createElement('div');
    heading.className = 'st-heading';
    heading.innerHTML = illustration(number,key,title,chapter,'B');
    caption.before(heading);
    heading.append(caption);
    const scene = riskOpening(number,title);
    if (scene) {
      const room = panel.querySelector('svg[aria-label^="Komora dojrzewalni nocą"]');
      if (room) room.outerHTML = scene;
      else heading.insertAdjacentHTML('afterend','<div class="risk-opening">'+scene+'</div>');
    }
  } else panel.querySelector('.lc-stepper-head')?.insertAdjacentHTML('afterbegin',illustration(number,key,title,chapter,'B'));
  if (number === 'R01') styleChain(panel,'B');
  adaptLists(panel,'B',label);
  return true;
}

function riskOpening(number,title) {
  const {repeat, framed:frame, room, worker, fan, crate} = riskFactory();
  const framed=(id,label,art)=>frame(label,'<g data-landscape="vista-plant-'+id+'">'+art+'</g>');
  const inspector = worker(153,26,1.08,'#397581','#ffbd51');
  const colleague = worker(755,23,-1.1,'#506c91','#fff5d8','#c88459');
  const pallets = crate(-42,52)+crate(-42,112)+crate(794,109);
  const conveyor = '<path fill="#405769" d="M225 141H680V174H225Z"/>'+
    repeat(15,30,()=>'<circle cx="242" cy="157" r="11" fill="#b9d1d2"/><circle cx="242" cy="157" r="3" fill="#527384"/>');
  const beacon = '<path fill="#ae4533" d="M426 89V62a24 24 0 0 1 48 0V89Z"/><path stroke="#ffda91" stroke-width="5" d="M437 66q0-12 9-14M450 16v9M402 38l10 8M498 38l-10 8"/><path fill="#486276" d="M418 86h64v13h-64Z"/>';
  if (number==='R01' && title.startsWith('Łańcuch od')) return framed('peel','Inspektor zauważa skórkę banana na przejściu',room+pallets+
    '<path fill="#5b8491" d="M310 118V15H590V118Z"/><path fill="#b8d5d8" d="M322 118V25H578V118Z"/>'+
    repeat(5,0,i=>'<path stroke="#7199a1" d="M322 '+(39+i*17)+'h256"/>')+
    '<path stroke="#ffe294" stroke-width="6" d="M310 120l-82 60M590 120l82 60"/><ellipse fill="#688f91" stroke="none" cx="450" cy="157" rx="76" ry="7"/><path fill="#ffcc47" d="M446 108l12-2-2 17q20 23 62 13-16 29-63 7l-6 22-12-2 3-23q-33 25-63 5 38 1 67-22Z"/><path fill="#fff1aa" d="M444 123l12 0-5 23Z"/>'+inspector);
  if (number==='R01' && title.includes('wózek przy rampie')) return framed('fork','Wózek widłowy przy rampie rozładunkowej',room+pallets+
    '<path fill="#a2cdd8" d="M210 0H675V119H210Z"/><circle cx="585" cy="45" r="27" stroke="none" fill="#ffdd90"/><path fill="#72939f" stroke="none" d="M210 120V69L300 32V69L390 32V85H675V120Z"/><path fill="#486478" d="M278 105V32H406L433 105H421L396 43H290V105Z"/><path fill="#ffbb43" d="M246 139V89H335L354 105H446V139Z"/><path stroke-width="9" d="M454 15V137H630M270 103H314M270 114H314"/>'+
    repeat(2,128,()=>'<circle fill="#293d4d" cx="290" cy="141" r="24"/><circle fill="#c6d9d9" cx="290" cy="141" r="10"/>')+crate(472,72)+colleague);
  if (number==='R03' && title.includes('Serpuchowie')) return framed('radar','Nocny dyżur w stanowisku dowodzenia w Serpuchowie',
    '<path fill="#19344d" d="M0 0H900V180H0Z"/>'+repeat(5,185,()=>'<rect x="4" y="12" width="157" height="111" rx="9" fill="#466278"/><rect x="12" y="21" width="141" height="92" rx="6" fill="#163a49"/><path stroke="#549092" d="M20 67H146M83 25V108"/><g stroke="#76c1b2"><circle cx="83" cy="67" r="36"/><circle cx="83" cy="67" r="20"/><path d="M83 67l24-27"/></g>')+
    '<path fill="#3a5466" d="M0 129H900V180H0Z"/>'+repeat(23,39,i=>'<rect x="4" y="142" width="26" height="12" fill="'+(i%4?'#83b1b1':'#ffb05b')+'"/>')+
    '<path fill="#20354b" d="M382 28H519V129H382Z"/>'+beacon+
    worker(255,24,1.1,'#5b7467','#50655a')+'<path stroke-width="7" d="M227 67Q213 22 257 22M226 73L257 84H273"/><rect fill="#526477" x="217" y="50" width="24" height="31" rx="10"/>');
  if (number==='R03' && title.includes('alarm czujnika w dojrzewalni')) return framed('alert','Alarm w dojrzewalni',room+pallets+fan(300,'')+fan(600,'')+beacon+inspector);
  if ((number==='R04' && title.includes('wprost z obserwacji')) || (number==='R05' && title.startsWith('Reguła zatrzymania'))) {
    const pair = number==='R05';
    return framed(pair?'pair':'audit',pair?'Dwaj audytorzy obserwują tę samą taśmę kontroli':'Kontrola kiści bananów przed otwarciem skrzynek',
      room+pallets+conveyor+repeat(3,148,()=>crate(233,80))+inspector+(pair?colleague:''));
  }
  if (number==='R04' && title.includes('z pomiaru i normy')) return framed('gauge','Pomiar ciśnienia otwarcia zaworu',room+inspector+
    '<path stroke-width="22" stroke="#47768b" d="M238 121H740M450 117V66"/><circle fill="#fff9da" cx="450" cy="55" r="41"/>'+
    repeat(9,0,i=>'<path transform="rotate('+(i*30-120)+' 450 55)" d="M450 21v7"/>')+
    '<path stroke="#9e3732" stroke-width="5" d="M450 55l20-18"/><circle fill="#253b52" cx="450" cy="55" r="5"/><path fill="#f3b95d" d="M551 91l90 60V91l-90 60Z"/><path stroke-width="8" d="M596 116V65M565 65H627"/>');
  if (number==='R06' && title.includes('łożyska: wersja wyjściowa')) return framed('sensor','Czujnik temperatury na łożysku wentylatora',room+pallets+inspector+fan(360,'')+
    '<path stroke-width="5" d="M360 84H515V49H570"/><rect x="561" y="24" width="133" height="103" rx="6" fill="#577484"/><path fill="#fff7db" d="M571 36H684V90H571Z"/><text x="627" y="73" font-size="21" text-anchor="middle" fill="#243d50" stroke="none">śr. 82°C</text><circle cx="583" cy="108" r="7" fill="#ffd379"/>');
  if (number==='R06' && title.includes('raport o linie dźwigu')) return framed('load','Dźwig unosi ładunek na linie',room+inspector+
    '<path fill="#efa945" d="M0 0H900V21H0Z"/>'+repeat(18,50,()=>'<path d="M0 20L25 1L50 20"/>')+
    '<path stroke-width="5" d="M438 0V45H462V0M450 45v10q19 15 0 21q-10 0-12-9"/><path d="M382 106L450 74L518 106"/><ellipse fill="#719598" stroke="none" cx="450" cy="173" rx="97" ry="5"/><path fill="#bf8150" d="M365 104H535V154H365Z"/><path stroke="#ffe49f" stroke-width="8" d="M382 107v44M518 107v44"/>');
  if (number==='R07' && title.includes('dwie oferty')) return framed('offers','Dział zakupów porównuje modele wentylatorów A i B',room+fan(340,'A')+fan(560,'B')+inspector+colleague);
  if (number==='R08' && title.includes('dwa wentylatory, jeden staje')) return framed('outage','Komora dojrzewalni o 02:40. Wentylator 1 pracuje, wentylator 2 stoi. Oba mają R = 0.9.',
    '<path fill="#243d50" d="M0 0H900V180H0Z"/>'+repeat(10,95,()=>'<path stroke="#39586c" d="M35 0V180"/>')+pallets+
    '<text fill="#ffda84" stroke="none" font-size="29" x="450" y="92" text-anchor="middle">02:40</text>'+
    repeat(2,380,i=>'<g transform="translate(52 -7) scale(.8)">'+fan(260,'')+'</g>'+
      '<path stroke="'+(i?'#fb9074':'#83d9bb')+'" stroke-width="5" d="'+(i?'M245 42l30 30m0-30l-30 30':'M235 48q13-20 36-12M284 69q-12 21-35 12')+'"/>'+
      '<text fill="#fff6d8" stroke="none" text-anchor="middle" font-size="21" x="260" y="144">'+(i?'nr 2 stoi':'nr 1 pracuje')+'<tspan x="260" dy="25">R = 0.9</tspan></text>'));
  return '';
}
