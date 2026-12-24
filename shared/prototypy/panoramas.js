// Krótkie winiety do przypadków. Obserwacje i wyniki pozostają w rycinach.
function statsPanorama(number, key, chapter) {
  const cases = {ch2:'school',ch3:'friends',ch4:'ice',ch5:'film',ch6:'hotel',ch7:'course',ch8:'lab',ch9:'survey'};
  const topic = number==='09' && /^[2-9]\.1$/.test(key) ? cases[chapter] :
    number==='11' && key==='Karta projektu' ? {ch1:'school',ch2:'ice',ch3:'ship'}[chapter] :
    ({'01/1.4':'survey','03/4.10':'bus','04/1.4':'pizza','05/1.1':'phone','10/1.2':'course'})[number+'/'+key];
  if (!topic) return '';
  const row = (n, dx, draw) => Array.from({length:n},(_,i)=>'<g transform="translate('+i*dx+' 0)">'+draw(i)+'</g>').join('');
  const frame=(alt,svg)=>'<svg class="st-panorama" overflow="hidden" viewBox="0 0 840 144" role="img" aria-label="'+alt+'" fill="none" stroke="#20394e" stroke-width="1.3" stroke-linejoin="round" stroke-linecap="round">'+(['ice','bus'].includes(topic)?'<g data-art-slot="'+topic+'"><g>'+svg+'</g></g>':'<g data-landscape="vista-'+(number==='10'?'marks':topic)+'">'+svg+'</g>')+'</svg>';
  const outside='<path fill="#c6e4ea" stroke="none" d="M0 0H840V144H0Z"/><circle stroke="none" fill="#ffd584" cx="674" cy="39" r="31"/><path stroke="none" fill="#94b7bc" d="M0 76Q123 12 291 78T623 69Q752 34 840 58V144H0Z"/>';
  const water='<path fill="#38758a" stroke="none" d="M0 98Q157 86 353 99T840 89V144H0Z"/><path stroke="#bce2e2" d="M28 115h74m12 13h63m493-21h118m-54 21h83M333 127h153"/>';
  const desk='<path fill="#eac79a" stroke="none" d="M0 0H840V144H0Z"/><path stroke="#cca476" d="M0 35H840M0 102H840M203 35V102M607 102V144M731 0V35"/>';
  if (topic==='ice') {
    function bird(x,y,s,kind) {
      return `<g transform="translate(${x} ${y}) scale(${s})">
        <ellipse rx="45" ry="5" fill="#98bfce" stroke="none"/>
        <path fill="#ee9438" d="M-19-9L-4-10L4-2L-15 0ZM3-10L17-8L28-1H5Z"/>
        <path fill="#1e374e" d="M-31-8Q-21-26-19-74Q-20-103 6-100Q25-97 20-74C17-59 44-21 17-7Z"/>
        <path fill="#fffcf0" stroke="none" d="M14-76Q-8-67-4-33L-10-10H16Q37-25 16-62Z"/>
        <path fill="#345875" d="M-12-62Q-41-38-38-21Q-19-30-10-43"/>
        ${kind===1?'<path fill="#fffdf3" d="M-10-81Q1-92 17-85L18-65L0-69Z"/><path d="M-6-72L16-63"/>':kind===2?'<path stroke="white" stroke-width="6" d="M-15-88L-2-93L7-89"/>':''}
        <path fill="${kind===2?'#f68d33':'#354c5c'}" d="M16-85L39-79L16-76Z"/>
        <circle cx="9" cy="-85" r="3" fill="#182939" stroke="#fff9df" stroke-width="1.5"/></g>`;
    }
    return frame('Pingwiny Adelie, Chinstrap i Gentoo na lodzie.',outside+
      '<path fill="#83adbd" stroke="none" d="M0 83L141 12L218 76L296 47L412 99L545 28L628 79L747 38L840 76V130H0Z"/><path fill="#fff" stroke="none" d="M65 50L141 12L184 48L140 33L111 50L120 35ZM502 51L545 28L582 51L541 43Z"/>'+water+
      '<path fill="#f3fbff" stroke="none" d="M95 144L167 110L364 99L590 106L733 144Z"/>'+bird(256,126,.83,0)+bird(405,119,.91,1)+bird(566,129,1.14,2));
  }
  if (topic==='ship') return frame('Transatlantyk z czterema kominami na morzu.',outside+
    '<path fill="#fff6da" d="M180 98V60H263V43H586V58H666V98Z"/>'+
    row(4,77,()=>'<path fill="#e2a04b" d="M266 43L260 9H296L302 43Z"/><path fill="#20394e" d="M260 9H296L298 19H262Z"/>')+
    row(25,18,()=>'<path stroke-width="6" d="M201 70h5"/>')+
    '<path fill="#253b52" d="M98 76Q414 96 746 72L675 122H158Z"/><path stroke="#ffbf52" d="M125 85Q418 102 717 80"/><path d="M161 72V17L291 60M650 67V16L569 54"/>'+water);
  if (topic==='film') return frame('Taśma filmowa na stole montażowym i klaps.',desk+
    '<path fill="#2b485c" d="M0 35H840V128H0Z"/>'+row(35,25,()=>'<path stroke="#fdf1d9" stroke-width="6" d="M6 44h9M6 119h9"/>')+
    row(9,100,i=>'<path fill="'+['#89bfc6','#f3d9a1','#7193a5'][i%3]+'" d="M4 54H94V109H4Z"/><circle cx="65" cy="68" r="9" fill="#ffce88" stroke="none"/><path fill="#416578" stroke="none" d="M4 105L38 71L61 94L77 82L94 106Z"/>')+
    '<g transform="translate(326 49) rotate(-5)"><path fill="#23374b" d="M0 0H184V96H0Z"/><path fill="#faf6e9" d="M0 0L180-25L183-6L3 19Z"/><path stroke="#f8efdc" d="M12 43H172M12 64H172M83 43V86"/>'+
    row(5,34,i=>'<path stroke-width="12" d="M'+(15)+' '+(4-4.7*i)+'l11 8"/>')+'</g>');
  if (topic==='lab') return frame('Statyw z probówkami i mikroskop w laboratorium.','<path fill="#26586a" stroke="none" d="M0 0H840V144H0Z"/><path fill="#9cd0d3" stroke="none" d="M470 0H760V111H470Z"/><path stroke="#e1f4ef" stroke-width="6" d="M615 0V111M470 46H760"/>'+
    '<path fill="#f7fcf6" d="M0 120H840V144H0Z"/>'+row(6,45,i=>'<g transform="translate(144 27)"><rect width="22" height="89" rx="11" fill="#fff"/><path stroke="#ad4354" stroke-width="14" d="M11 45V77"/><rect x="-3" width="28" height="17" rx="3" fill="'+(i%2?'#e4b948':'#936896')+'"/></g>')+
    '<path fill="#54879b" d="M115 60H418V73H115ZM115 110H418V124H115Z"/><g transform="translate(509 3) scale(2.3)">'+engravings.lens+'</g>');
  if (['school','hotel','pizza','bus'].includes(topic)) {
    const city=outside+'<g stroke="none">'+row(10,86,i=>`
      <g transform="translate(0 ${[68,47,59,28][i%4]})">
        <path fill="${['#79a3ae','#91b4b8','#648f9c'][i%3]}" d="M0 0H82V115H0Z"/>
        <path stroke="#b6d2d0" stroke-width="9" stroke-dasharray="8 12" d="M9 17H78M9 37H78M9 57H78"/>
      </g>`)+
      '<path fill="#44776d" d="M0 107Q30 46 95 85Q150 48 219 112H570Q627 52 684 86Q746 37 840 92V133H0Z"/>'+
      '<path fill="#d9b685" d="M0 112H840V144H0Z"/><path fill="#476577" d="M0 132H840V144H0Z"/></g>';
    if (topic==='bus') return frame('Autobus miejski dojeżdża do przystanku.',city+`
      <g stroke="none">
        <ellipse cx="357" cy="134" rx="213" ry="6" fill="#263e53"/>
        <path fill="#294965" d="M578 28H618V65H578ZM596 65H601V132H596Z"/>
        <rect x="582" y="32" width="32" height="29" rx="2" fill="#fffdf3"/>
        <rect x="586" y="41" width="24" height="11" rx="2" fill="#274666"/>
        <path stroke="#bcdae1" stroke-width="4" stroke-dasharray="3 2" d="M588 45H608"/>
        <circle cx="591" cy="53" r="2" fill="#274666"/><circle cx="606" cy="53" r="2" fill="#274666"/>
        <path fill="#98cbd2" opacity=".8" d="M641 47H801V119H641Z"/>
        <path stroke="#214557" stroke-width="5" d="M642 132V46H799V132M720 46V119M665 131V105H777V131"/>
        <path stroke="#ad4938" stroke-width="8" d="M630 43H812M658 104H784"/>
        ${lcStory.at(147,8,1,lcStory.bus())}
      </g>`);
    if (topic==='pizza') return frame('Dwie pizzerie przy tej samej ulicy.',city+row(2,348,i=>`
      <g transform="translate(91 0)" stroke="none">
        <path fill="#ffe5b5" d="M0 124V22H301V124Z"/>
        <path fill="#214557" d="M14 68H287V118H14Z"/>
        <path fill="#83b5bc" d="M19 72H116V111H19ZM185 72H282V111H185Z"/>
        <path fill="#d7ece6" d="M19 72H72L32 111H19ZM185 72H238L198 111H185Z"/>
        <path fill="#bf7549" d="M126 70H175V124H126Z"/>
        <path fill="#fdf9dd" d="M0 35H301L315 67H-14Z"/>
        <path stroke="${i?'#286b61':'#ad4536'}" stroke-linecap="butt" stroke-width="32" stroke-dasharray="22 22" d="M-14 51H315"/>
        <circle cx="150" cy="33" r="30" fill="#a65034"/><circle cx="150" cy="33" r="25" fill="#ffce65"/>
        ${row(3,12,j=>'<circle cx="138" cy="'+[37,22,42][j]+'" r="6" fill="#b44735"/>')}
      </g>`));
    if(topic==='hotel') return frame('Hotel i wejście do recepcji.',`
      <path fill="#203653" stroke="none" d="M0 0H840V144H0Z"/>
      <circle cx="731" cy="34" r="23" fill="#fff0b6"/>
      <path fill="#355977" stroke="none" d="M0 57H89V34H147V107H667V74H755V48H840V144H0Z"/>
      <g stroke="none">
        <path fill="#b55b40" d="M175 130V0H665V130Z"/>
        ${row(10,48,i=>'<path fill="'+(i%3?'#ffc974':'#293e52')+'" d="M190 11H217V33H190ZM190 47H217V69H190ZM190 84H217V114H190Z"/>')}
        <path fill="#f6ce8e" d="M321 128V0H519V128Z"/>
        <path fill="#18354b" d="M341 11H499V51H341ZM361 70H479V136H361Z"/>
        <text x="420" y="39" text-anchor="middle" fill="#ffdb8d" font-size="24" font-weight="700" letter-spacing="5">HOTEL</text>
        <path fill="#8f3735" d="M320 58H520L545 78H295Z"/>
        <path stroke="#eba35b" stroke-width="6" d="M300 78H540M322 78V130M518 78V130M420 80V127"/>
        <path fill="#647584" d="M0 126H840V144H0Z"/><path fill="#c4513c" d="M364 126H476L510 144H330Z"/>
      </g>`);
    return frame('Budynek szkoły w kalifornijskim okręgu.',outside+`
      <g stroke="none">
        <path fill="#61967f" d="M0 104Q145 43 257 104T648 92T840 84V144H0Z"/>
        <path fill="#d38964" d="M149 124V35H691V124Z"/>
        <path fill="#914637" d="M135 40L161 22H679L705 40Z"/>
        ${row(12,44,()=>'<path fill="#324f66" d="M166 50H191V73H166ZM166 87H191V110H166Z"/><path stroke="#ffe0a6" d="M166 59H191M166 96H191"/>')}
        <path fill="#f7e6bf" d="M351 124V38L420 5L489 38V124Z"/>
        <path fill="#294461" d="M389 124V74H451V124Z"/><path stroke="#fff4de" d="M420 77V123"/>
        <path fill="#eed4a7" d="M381 124H461L511 144H331Z"/>
        <circle cx="420" cy="42" r="19" fill="#fff"/><path stroke="#142842" stroke-width="3" d="M420 30V42L430 49"/>
        ${row(2,646,()=>'<path stroke="#6b4d40" stroke-width="8" d="M97 70V131"/><ellipse cx="97" cy="70" rx="34" ry="47" fill="#28665e"/><ellipse cx="84" cy="62" rx="23" ry="33" fill="#49927b"/>')}
      </g>`);
  }
  if (topic==='phone') return frame('Test na biurku, obok telefon i plecak.',desk+
    '<g transform="translate(250 7) rotate(7)"><path fill="#fffaf1" d="M0 0H159V164H0Z"/>'+row(4,32,()=>'<path stroke="#7899a6" stroke-width="4" d="M14 30h18M14 57h18M14 84h18"/>')+'</g><g transform="translate(443 10) scale(2.2)">'+motifs.phone+'</g><rect x="603" y="18" width="136" height="148" rx="34" fill="#357780"/><rect x="616" y="77" width="110" height="76" rx="14" fill="#255665"/><path d="M627 92H714" stroke="#eac789"/>');
  if (topic==='friends') return frame('Osiem osób z grona znajomych studenta.',outside+
    '<path fill="#417572" stroke="none" d="M0 84Q70 46 175 78T414 73T695 70T840 76V144H0Z"/>'+
    '<path fill="#bd744e" stroke="none" d="M252 90V35H367L420 4L475 35H588V90Z"/>'+
    row(10,32,()=>'<path fill="#263e53" stroke="#ffedc8" d="M267 45H283V80H267Z"/>')+
    row(8,101,i=>lcStory.profile(65, [94,108,88,102,93,106,88,105][i],i%2?-.88:.88,{
      coat:['#344e75','#b74e39','#3c7976','#dd9139'][i%4],shade:['#243756','#773136','#25505b','#a55b34'][i%4],
      hair:['#452832','#743a2a','#152942'][i%3],bun:[1,4,7].includes(i),glasses:i===2||i===5,
      skin:i%3===0?'#d99263':'#f7b77f',mood:['speaking','smile','listening','speaking','pleased','smile','calm','listening'][i]})));
  const computer = topic==='course';
  const columns=number==='10';
  const sheet=columns?
    '<path fill="#387a78" d="M280 23H560V42H280Z"/>'+row(4,70,()=>'<path stroke="#97b1bc" stroke-width="5" stroke-dasharray="38 18" d="M288 54H344M288 71H344M288 88H344"/>'):
    row(3,76,()=>'<path fill="#91c6c8" d="M313 40H329V56H313ZM313 77H329V93H313Z"/><path stroke="#345475" stroke-width="4" d="M340 48H373M340 85H368"/>')+
    '<path stroke="#aa3b36" stroke-width="4" d="M312 45L320 53L337 32M465 82L472 89L488 68"/>';
  return frame(columns?'Podgląd tabeli z wynikami ocen kursów.':computer?'Formularz kursu na ekranie komputera.':'Arkusze ankiety i ołówek na biurku.',
    desk+'<g stroke="none">'+
    (computer?'<rect x="232" y="7" width="376" height="119" rx="10" fill="#19384e"/><path fill="#f7f5e6" d="M244 17H596V114H244Z"/><path fill="#8aaeba" d="M232 126H608L645 141H195Z"/>':
      '<path fill="#efeee0" d="M210 37L504-8L530 144H229Z"/><path fill="#fffdf2" d="M276 6H584V144H276Z"/><path fill="#386e78" d="M313 16H462V23H313Z"/>')+
    sheet+'<circle cx="131" cy="77" r="53" fill="#b9784b"/><circle cx="120" cy="68" r="49" fill="#fff9e6"/><path stroke="#fff9e6" stroke-width="11" d="M161 57Q200 67 161 82"/><circle cx="120" cy="68" r="38" fill="#603737"/>'+
    '<g transform="translate(709 11) rotate(32)"><path fill="#ffbc46" d="M0 0H16V95L8 114L0 95Z"/><path fill="#142842" d="M5 107H11L8 114Z"/><path fill="#bd4938" d="M0 0H16V15H0Z"/></g></g>');
}

// Ten sam profil V-1 co we wprowadzeniu. Miniatura przy tytule i scena
// korzystają z jednej sylwetki. Mapa pozostaje osobną, aktywną ryciną.
const flyingBomb = `<g transform="translate(34 33) scale(.205)" stroke="none">
  <path fill="#81978c" d="M-12-9L23-69H56L30-8ZM-118-2L-101-28H-85L-96-1Z"/>
  <path fill="#405655" d="M-116 0L-121-38H-99L-81 0ZM-44-13L-40-32H-18L-12-13Z"/>
  <path fill="#d4dfd6" d="M-121-4L-24-14Q31-18 83-15Q115-13 134-4L138 0L134 5Q112 17 70 17H6L-121 5Z"/>
  <path fill="#435952" d="M-121-4L-24-14Q31-18 83-15Q119-13 136-3L130 3L92 1L70 5L39 0L-13 4L-121 1Z"/>
  <path fill="#748778" d="M-119 0H-96L-114 23H-131ZM-19-3L30-2L-15 64H-51Z"/>
  <path fill="#344852" d="M-150-47H-86L-58-53H-12V-26H-58L-86-32H-150Z"/>
  <path fill="#a2b3aa" d="M-150-47H-86L-58-53H-12V-41H-60L-86-39H-150Z"/>
  <ellipse cx="-12" cy="-39" rx="5" ry="13" fill="#102335" stroke="#bfd0c5" stroke-width="2"/>
</g>`;
engravings.v1 = flyingBomb;

function londonScenes() {
  const frame=(step,alt,art)=>`<svg class="st-london st-london-${step}" overflow="hidden" viewBox="0 0 330 340" role="img" aria-label="${alt}" fill="none">${art}</svg>`;
  const skyline=`<path fill="#142842" d="M0 0H330V226H0Z"/>
    <path fill="#345978" d="M0 75Q78 38 187 74T330 59V218H0Z"/>
    <circle cx="280" cy="50" r="22" fill="#fff1bc"/>
    <path fill="#fff1bc" opacity=".23" d="M8 177L151 0H214ZM299 180L66 0H147Z"/>
    <path fill="#142842" d="M0 150V114L31 99L55 120V100H66Q67 78 84 74V64H91V74Q108 78 109 100H122V131L162 102L189 132H272V96H289V119H330V178H0Z"/>
    <path stroke="#142842" stroke-width="2" d="M87 68V53M82 58H92"/>
    <path stroke="#597890" stroke-width="4" stroke-dasharray="4 4" d="M66 107H110"/>
    <path fill="#3c7285" d="M0 154H330V228H0Z"/>
    <path stroke="#94bfcd" stroke-width="3" d="M15 169H81M217 181H277M61 194H99M279 202H329M13 186H33"/>
    <path fill="#223952" d="M0 212L52 183L108 212L158 195L191 206L265 186L330 210V340H0Z"/>`;
  return frame(1,'Londyn, lato 1944. Nad Tamizą przelatuje V-1. Mieszkaniec wskazuje mapę i mówi „Oni celują w naszą dzielnicę!”',skyline+`
    <g transform="translate(41 -14) rotate(6) scale(2.55)">
      <path fill="#ffb05b" d="M4 23L-12 24L4 27Z"/>${flyingBomb}
    </g>
    <text x="12" y="21" font-size="12" fill="#fff9e6" font-weight="700">LONDYN · LATO 1944</text>
    ${lcStory.profile(54,270,.98,{bun:true,hair:'#894234',coat:'#c4573a',shade:'#802f37',mood:'worried'})}
    ${lcStory.profile(173,249,1.04,{coat:'#527693',mood:'speaking'})}
    <path fill="#f7b77f" d="M260 264L279 244L311 230Q321 232 314 238L292 251Q304 256 289 268L270 277Z"/>
    <path fill="#fff9e6" d="M247 262L267 250L282 272L262 289Z"/>
    <path fill="#3d6182" d="M121 293Q141 260 164 290L180 309L252 255L275 283L204 350H146Z"/>
    <path fill="#fff9e8" d="M140 107H311Q320 107 320 116V157Q320 164 310 164H241L221 182L224 164H140Q132 164 132 155V116Q132 107 140 107Z"/>
    <text x="226" y="130" text-anchor="middle" fill="#142842" font-size="16" font-weight="700">Oni celują w naszą<tspan x="226" dy="21">dzielnicę!</tspan></text>`)+
  frame(2,'Analityk przy biurku dzieli mapę Londynu na kwadraty za pomocą linijki.',`
    <path fill="#295363" d="M0 0H330V340H0Z"/>
    <g transform="translate(151 0) scale(.54 .74)">${skyline}</g>
    <path stroke="#c48b57" stroke-width="9" d="M146 0V168H330M241 0V168M150 80H330"/>
    <path fill="#9c573a" d="M0 213H330V340H0Z"/>
    <g transform="rotate(13 87 148)">${lcStory.profile(87,148,1.42,{coat:'#386d72',hair:'#48323a',glasses:true,mood:'reading'})}</g>
    <g transform="matrix(1 .05 -.68 .85 185 214)">
      <path fill="#fff3cd" d="M-10-10H180V126H-10Z"/>
      <path stroke="#75aabb" stroke-width="11" d="M0 50Q28 9 69 44T151 52"/>
      ${Array.from({length:10},(_,i)=>`<path stroke="#aa9577" d="M${i*16} 0V96M0 ${i*10}H144"/>`).join('')}
      <path fill="#ffbb52" d="M-8 71H159V87H-8Z"/><path stroke="#804428" stroke-width="6" stroke-dasharray="2 6" d="M0 74H155"/>
    </g>
    <path stroke="#f8b545" stroke-width="8" d="M216 181L232 253"/>
    <path fill="#142842" d="M228 253L234 264L236 252Z"/>
    <path fill="#f7b77f" d="M179 236L199 214Q208 206 222 208Q236 207 227 217L215 219L228 224Q234 236 210 244L193 251Z"/>
    <path fill="#fff9e6" d="M160 246L181 224L206 250L189 269Z"/>
    <path fill="#4a8181" d="M10 217Q28 177 63 210L92 258L174 231L196 265L98 313Q23 345 10 217Z"/>`);
}

// Dwa kadry korzystają z jednego sterowania i istniejących opisów kroków.
function courtScenes(panel) {
  const root = panel.querySelector('#p5_court .p5t');
  const rows = [...root.querySelectorAll('.p5t-row:not(.is-head)')];
  const titles = [...root.querySelectorAll('.p5t-h')];
  const speeches = [
    ['Zakładamy niewinność oskarżonego.', 'Zakładamy, że telefon nie wpływa na koncentrację.'],
    ['Przejrzyjmy dowody złożone w sądzie.', 'Sprawdźmy wyniki testu 80 studentów.'],
    ['Winny!', 'Odrzucamy H₀.'],
    ['Wina nie została wykazana.', 'Brak podstaw do odrzucenia H₀.']
  ];
  const courtroom = `
    <path fill="#d9b685" stroke="none" d="M0 0H330V230H0Z"/>
    <path fill="#98593d" d="M-2 86H332V186H-2Z"/>
    <path stroke="#603f34" stroke-width="6" d="M0 94H330M23 95V180M49 95V180M278 95V180M306 95V180"/>
    ${[20,266].map(x=>`<g transform="translate(${x} 0)">
      <path fill="#f2d5a5" d="M4 0H38V77H4ZM0 78H42V87H0Z"/>
      <path stroke="#b1865e" d="M12 0V72M21 0V72M30 0V72"/></g>`).join('')}
    <path fill="#794337" d="M64 181V63Q64 31 96 31H159Q185 31 185 63V181Z"/>
    <path fill="#854d47" stroke="#dcaf67" d="M73 174V60Q73 40 95 40H152Q175 40 175 60V174Z"/>
    <g transform="translate(189 15)" stroke="#624331">
      <path d="M30 4V56M9 55H51M5 13H55M6 14L-3 35H16L6 14M54 14L44 35H64L54 14"/>
      <path fill="#f9d277" d="M-4 35Q6 52 17 35ZM43 35Q54 52 65 35Z"/>
      <circle cx="30" cy="12" r="5" fill="#f9d277"/>
    </g>`;
  const lab = `
    <path fill="#d3e2d9" stroke="none" d="M0 0H330V230H0Z"/>
    <path fill="#90c4d2" d="M8 -2H151V139H8Z"/>
    <circle cx="49" cy="44" r="20" fill="#ffe2a3" stroke="none"/>
    <path fill="#668e8d" stroke="none" d="M10 83Q42 56 73 79T150 72V137H10Z"/>
    <path fill="#c47f5c" d="M30 133V93H128V133Z"/>
    <path fill="#844639" d="M21 93L43 73H117L135 93Z"/>
    <path stroke="#fff4dd" stroke-width="6" d="M77 0V138M10 32H150M4 138H156"/>
    <path fill="#92644a" d="M269 0H332V157H269Z"/>
    ${[0,57].map(y=>`<g transform="translate(274 ${y})">
      <path fill="#477a80" d="M0 5H14V47H0Z"/><path fill="#e1a555" d="M14 12H27V47H14Z"/>
      <path fill="#973f3a" d="M40 4L53 8L40 47L27 43Z"/>
      <path stroke="#fff2cb" d="M4 14H10M18 37H23M42 14L48 16"/>
      <path fill="#c59365" d="M-8 47H60V55H-8Z"/></g>`).join('')}
    <path fill="#54777e" d="M199 181V72Q199 52 217 52H267Q285 52 285 72V181Z"/>`;
  function portrait(judge) {
    const options=judge ?
      {coat:'#30394b',hair:'#a7a6a0',glasses:true,mood:['calm','reading','speaking','listening']} :
      {coat:'#327b7b',shade:'#235263',skin:'#cc885d',hair:'#5d3830',bun:true,mood:['listening','reading','speaking','calm']};
    return lcStory.profile(judge?115:223,104,judge?1.06:-1.06,options)+
      (judge?`<path fill="#815080" stroke="none" d="M100 133L114 126L131 134L135 167H93Z"/>
        <path stroke="#ebbe63" stroke-width="5" d="M82 115Q116 183 149 115"/>
        <circle cx="115" cy="150" r="9" stroke="none" fill="#ebbe63"/>`:'');
  }
  const bench = `
    <path fill="#a56542" d="M-2 166H332V230H-2Z"/>
    <path fill="#e1a962" d="M-2 183H332V193H-2Z"/>
    <path stroke="none" fill="#30394b" d="M72 124Q57 131 60 167Q61 179 78 179H128V155H91L94 141"/>
    <path fill="#edb282" d="M127 157L151 151Q166 152 165 166L152 175H127Z"/>
    <g class="court-files">
      <path fill="#e8b764" d="M165 175L148 118L193 114L204 121L267 111L252 175Z"/>
      <path fill="#fff7df" d="M160 112L207 119L260 105L245 167L209 174L174 166Z"/>
      <path d="M207 119L209 174M173 127L196 130M177 137L198 140M219 128L246 121M218 139L239 134"/>
      <path fill="#edb282" d="M239 158Q227 147 241 140L257 138L260 156L250 165Z"/>
    </g>
    <path fill="#fff0d3" d="M222 182L227 171H304V182Z"/><path fill="#984735" d="M218 165H300V173H218Z"/>
    <path stroke="#ebbb72" d="M17 204H312V225H17Z"/>`;
  const desk = `
    <path fill="#c78e5b" d="M-2 166H332V230H-2Z"/>
    <path fill="#935b41" d="M-2 200H332V230H-2Z"/>
    <path fill="#e1e9de" d="M105 187L120 170H218L235 187Z"/>
    <path stroke="#709097" stroke-dasharray="6 4" d="M125 177H211M120 182H221"/>
    <path stroke="none" fill="#327b7b" d="M265 125Q285 144 274 171Q270 180 253 180H210V157H243L242 139"/>
    <path fill="#cc885d" d="M210 159L187 161L173 174Q169 184 184 181L192 177H210Z"/>
    <path fill="#385367" d="M23 97H143L154 170H35Z"/>
    <path fill="#7fa3a9" d="M77 170H101L110 186H60Z"/>
    <circle cx="88" cy="133" r="11" fill="#aac6be"/>
    <g class="court-files"><rect x="84" y="46" width="79" height="62" rx="6" fill="#fff9e6"/>
      <path stroke="#58918d" stroke-width="5" d="M96 60H149M96 71H149M96 82H149M96 93H149"/>
      <path stroke="#fff9e6" d="M113 56V99M133 56V99"/></g>
    <path fill="#233e50" d="M263 190L279 167H316L303 190Z"/><path fill="#92c6cc" d="M271 186L282 171H310L300 186Z"/>`;
  root.className='court-pair';
  root.replaceChildren();
  titles.forEach((title,i)=>{
    const frame=document.createElement('div');
    frame.className='court-frame';
    frame.append(title);
    const speech=document.createElement('div');
    speech.className='court-speech';
    rows.forEach((row,j)=>{
      const cell=row.querySelectorAll('.p5t-c')[i];
      cell.classList.add('court-line');
      cell.querySelector('b').textContent=speeches[j][i];
      const copy=cell.cloneNode(true); copy.classList.remove('p5t-c'); speech.append(copy);
    });
    frame.append(speech);
    frame.insertAdjacentHTML('beforeend',`<svg viewBox="0 0 330 230" aria-hidden="true" fill="none" stroke="#20394e" stroke-width="1.25" stroke-linejoin="round" stroke-linecap="round">
      ${i?lab:courtroom}${portrait(!i)}${i?desk:bench}</svg>`);
    root.append(frame);
  });
}
