// Krótkie winiety do przypadków. Obserwacje i wyniki pozostają w rycinach.
function statsPanorama(number, key, chapter) {
  const cases = {ch2:'school',ch3:'friends',ch4:'ice',ch5:'film',ch6:'hotel',ch7:'course',ch8:'lab',ch9:'survey'};
  const topic = number==='09' && /^[2-9]\.1$/.test(key) ? cases[chapter] :
    number==='11' && key==='Karta projektu' ? {ch1:'school',ch2:'ice',ch3:'ship'}[chapter] :
    ({'01/1.4':'survey','03/4.10':'bus','04/1.4':'pizza','05/1.1':'phone','10/1.2':'course'})[number+'/'+key];
  if (!topic) return '';
  const row = (n, dx, draw) => Array.from({length:n},(_,i)=>'<g transform="translate('+i*dx+' 0)">'+draw(i)+'</g>').join('');
  const frame=(alt,svg)=>'<svg class="st-panorama" viewBox="0 0 840 144" role="img" aria-label="'+alt+'" fill="none" stroke="#20394e" stroke-width="2.4" stroke-linejoin="round" stroke-linecap="round">'+svg+'</svg>';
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
    '<path fill="#253b52" d="M98 76Q414 96 746 72L675 122H158Z"/><path d="M161 72V17L291 60M650 67V16L569 54"/>'+water);
  if (topic==='film') return frame('Taśma filmowa na stole montażowym i klaps.',desk+
    '<path fill="#2b485c" d="M0 35H840V128H0Z"/>'+row(35,25,()=>'<path stroke="#fdf1d9" stroke-width="6" d="M6 44h9M6 119h9"/>')+
    row(9,100,i=>'<path fill="'+['#89bfc6','#f3d9a1','#7193a5'][i%3]+'" d="M4 54H94V109H4Z"/>')+
    '<g transform="translate(326 49) rotate(-5)"><path fill="#23374b" d="M0 0H184V96H0Z"/><path fill="#faf6e9" d="M0 0L180-25L183-6L3 19Z"/><path stroke="#f8efdc" d="M12 43H172M12 64H172M83 43V86"/>'+
    row(5,34,i=>'<path stroke-width="12" d="M'+(15)+' '+(4-4.7*i)+'l11 8"/>')+'</g>');
  if (topic==='lab') return frame('Statyw z probówkami i mikroskop w laboratorium.',outside+
    '<path fill="#f7fcf6" d="M0 120H840V144H0Z"/>'+row(6,45,i=>'<g transform="translate(144 27)"><rect width="22" height="89" rx="11" fill="#fff"/><path stroke="#ad4354" stroke-width="14" d="M11 45V77"/><rect x="-3" width="28" height="17" rx="3" fill="'+(i%2?'#e4b948':'#936896')+'"/></g>')+
    '<path fill="#54879b" d="M115 60H418V73H115ZM115 110H418V124H115Z"/><g transform="translate(509 3) scale(2.3)">'+engravings.lens+'</g>');
  if (topic==='school'||topic==='hotel'||topic==='pizza'||topic==='bus') {
    const city=outside+row(8,111,i=>'<path fill="#819ea9" stroke="none" d="M0 118V'+[60,32,55][i%3]+'H93V118Z"/>')+
      '<path fill="#648a92" stroke="none" d="M0 111H840V144H0Z"/>';
    if (topic==='bus') return frame('Autobus miejski dojeżdża do przystanku.',city+
      '<path fill="#f1b753" d="M220 119V48Q220 29 240 29H563Q590 29 600 57L612 99V119Z"/>'+
      row(6,45,()=>'<path fill="#e4f7f6" d="M235 43H270V80H235Z"/>')+
      '<path fill="#35516a" d="M510 42H555V119H510ZM570 44H589L604 85H570Z"/><path d="M532 44V118" stroke="#c6e4ea"/><path fill="#fff4d8" d="M103 32H168V79H103Z"/><path d="M135 79V130"/>'+
      row(2,197,()=>'<circle cx="277" cy="118" r="15" fill="#21344c"/><circle cx="277" cy="118" r="7" fill="#dbece6"/>'));
    if (topic==='pizza') return frame('Dwie pizzerie przy tej samej ulicy.',city+row(2,348,i=>'<g transform="translate(91 0)"><path fill="#fff1d2" d="M0 122V40H301V122Z"/><path fill="#67899c" d="M18 72H182V110H18ZM221 70H279V122H221Z"/><path stroke="'+(i?'#28695d':'#ac4837')+'" stroke-width="35" stroke-dasharray="26 15" d="M-4 42H305"/><circle cx="149" cy="36" r="30" fill="#ffcc5e"/><path stroke="#af4436" stroke-width="11" d="M139 23h1m17 9h1m-21 13h1m18 7h1"/></g>'));
    const school=topic==='school';
    return frame(school?'Budynek szkoły w kalifornijskim okręgu.':'Hotel i wejście do recepcji.',city+
      '<path fill="#eabc85" d="M149 124V35H691V124Z"/>'+row(12,44,()=>'<path fill="#e8f7ed" d="M166 47H191V69H166ZM166 82H191V104H166Z"/>')+
      '<path fill="#f7e6bf" d="M351 124V32L420 5L489 32V124Z"/><path fill="#294461" d="M389 124V74H451V124Z"/><path stroke="#fff4de" d="M420 77V123"/>'+
      (school?'<circle cx="420" cy="42" r="19" fill="#fff"/><path d="M420 30V42L430 49"/>':'<text x="420" y="52" text-anchor="middle" fill="#20394e" font-size="24" font-weight="700" stroke="none">HOTEL</text>')+
      row(2,646,()=>'<path stroke-width="7" d="M97 70V131"/><ellipse cx="97" cy="70" rx="34" ry="47" fill="#518771"/>'));
  }
  if (topic==='phone') return frame('Test na biurku, obok telefon i plecak.',desk+
    '<g transform="translate(250 7) rotate(7)"><path fill="#fffaf1" d="M0 0H159V164H0Z"/>'+row(4,32,()=>'<path stroke="#7899a6" stroke-width="4" d="M14 30h18M14 57h18M14 84h18"/>')+'</g><g transform="translate(443 10) scale(2.2)">'+motifs.phone+'</g><rect x="603" y="18" width="136" height="148" rx="34" fill="#357780"/><rect x="616" y="77" width="110" height="76" rx="14" fill="#255665"/><path d="M627 92H714" stroke="#eac789"/>');
  if (topic==='friends') return frame('Osiem osób z grona znajomych studenta.',outside+
    row(8,92,i=>'<g transform="translate(98 '+(65+i%3*8)+')"><path fill="'+['#455471','#ecad54','#477e7c'][i%3]+'" d="M-44 80Q-44 25 0 25T44 80V98H-44Z"/><circle r="27" fill="'+['#f5c087','#bf855d','#edac79'][i%3]+'"/><path fill="#263951" d="M-26 0Q-34-38 0-33Q30-31 27 0L16-15Q0-8-20-13Z"/><path d="M-10 0v2M10 0v2M-5 12q5 4 10 0"/></g>'));
  return frame(topic==='course'?'Formularz kursu na ekranie komputera.':'Arkusze ankiety i ołówek na biurku.',desk+
    (topic==='course'?'<rect x="232" y="9" width="376" height="126" rx="10" fill="#314e65"/><path fill="#f7f5e6" d="M244 20H596V122H244Z"/><path fill="#95b5bd" d="M216 131H624L656 144H184Z"/>':
    '<path fill="#efeee0" d="M210 37L504-8L530 144H229Z"/><path fill="#fffdf2" d="M276 6H584V144H276Z"/>')+
    row(3,77,()=>'<path fill="#92bec0" d="M316 41H332V57H316ZM316 80H332V96H316Z"/><path d="M340 49H378M340 88H378"/>')+
    '<g transform="translate(638 26) rotate(32)"><path fill="#ffb64d" d="M0 0H16V95L8 114L0 95Z"/><path d="M0 93H16M0 14H16"/></g>');
}

// Londyn. Rysunki są oddzielone od symulowanej mapy trafień.
const flyingBomb = `<path fill="#81928b" d="M7 25L3 10H9L19 24L48 25Q56 25 61 30Q56 34 46 34H18L3 30Z"/>
  <path fill="#d2c49f" d="M13 24V17H28V25M3 13H34V20H3Z"/>
  <path fill="#667d7e" d="M24 29H37L30 46H17Z"/>`;
engravings.v1 = flyingBomb;

function londonScenes() {
  const repeat = (n,dx,shape)=>Array.from({length:n},(_,i)=>
    `<g transform="translate(${i*dx} 0)">${shape}</g>`).join('');
  const frame = (step,alt,art)=>`<svg class="st-london st-london-${step}" viewBox="0 0 330 340"
    role="img" aria-label="${alt}" fill="none" stroke="#233847" stroke-width="2.6"
    stroke-linejoin="round" stroke-linecap="round">${art}</svg>`;
  const skyline = `
    <path fill="#aec5c4" stroke="none" d="M0 0H330V196H0Z"/>
    <circle cx="246" cy="61" r="36" stroke="none" fill="#ffdfa1"/>
    <path fill="#e1dcca" stroke="none" d="M0 56Q24 29 60 49Q88 40 104 56ZM172 80Q201 55 219 71Q238 65 255 80Z"/>
    <path fill="#7b8888" opacity=".8" stroke="none" d="M256 140Q238 117 258 104Q246 82 275 77Q270 53 302 52Q304 31 330 34V84Q316 97 296 95Q302 112 277 116L271 140Z"/>
    <path fill="#708993" stroke="none" d="M0 121L40 102L68 120H120L144 105L163 120V92H170V120H192V111H210V120L240 104L276 123V99H285V120L315 106L330 118V156H0Z"/>
    <g transform="translate(95 0)" stroke-width="2">
      <path d="M0 76V51M-4 55H4"/>
      <path fill="#e9d8b8" d="M-5 75V62H5V75M-24 140V100H24V140Z"/>
      <path fill="#476371" d="M-27 102Q-24 79 -7 73H7Q24 79 27 102Z"/>
      <path d="M-9 101Q-8 80 0 73Q8 80 9 101M-29 104H29M-26 123H26"/>
      ${repeat(6,8,'<path d="M-20 109V119"/>')}
    </g>
    <path fill="#425d69" d="M0 145H330V170H0Z"/>
    <path fill="#89a8aa" stroke="none" d="M0 154H330V205H0Z"/>
    <path stroke="#f8dca8" d="M103 163H145M127 171H160M194 161H217M16 161H70"/>
    <g transform="translate(0 18)" stroke-width="1.7">
      ${repeat(8,44,'<path fill="#af7051" d="M0 164H44V202H0Z"/><path fill="#334d5b" d="M0 164L11 149H35L44 164Z"/><path fill="#88604e" d="M28 153V139H35V156Z"/><path stroke="#ffdb91" stroke-width="5" d="M9 172V178M21 172V178M33 172V178"/>')}
    </g>
    <g transform="translate(178 9) rotate(9) scale(1.43)" stroke-width="1.7">
      <path stroke="#f5e9d0" d="M-44 14H4M-35 18H0"/>${flyingBomb}
    </g>
    <text x="15" y="24" fill="#233847" stroke="none" font-size="13" font-weight="700" letter-spacing="1.3">LONDYN · LATO 1944</text>`;
  const face = `<path fill="#ecb27f" d="M-20 39V19Q-34 7 -26 -18Q-21 -31 2 -27Q23 -24 22 -6L31 7L23 9Q24 29 7 26V43Z"/>
    <path fill="#453e39" d="M-20 19Q-45 -8 -24 -28Q-4 -46 20 -29Q33 -23 20 -16L-3 -18L-8 1Q-22 -13 -18 6Z"/>
    <circle cx="14" cy="-2" r="2.6" fill="#233847" stroke="none"/><path d="M8 -10L17 -8M14 17L22 15"/>`;
  return frame(1,'Londyn, lato 1944. Nad Tamizą przelatuje V-1. Mieszkaniec wskazuje mapę i mówi „Oni celują w naszą dzielnicę!”', skyline + `
    <path fill="#435969" d="M0 212H330V340H0Z"/>
    <g transform="translate(53 249) scale(.93)">
      ${face}
      <path fill="#b76346" d="M-63 106L-55 63Q-54 42 -20 32L9 36Q39 42 46 107Z"/>
      <path fill="#eabf72" d="M-26 26L14 34L22 57L-32 40Z"/>
      <path fill="#98503e" d="M-28 -7Q-44 -41 -4 -43Q28 -46 25 -22L-7 -26Z"/>
      <path d="M-21 62Q-4 55 8 103"/>
    </g>
    <g transform="translate(148 232)">${face}
      <path fill="#496d6d" d="M-54 110L-50 67Q-49 42 -19 32L11 38L34 50L83 38L91 61L42 85L48 110Z"/>
      <path fill="#fff1d2" d="M-17 31L10 38L24 87Z"/>
      <path d="M-23 32L-27 51L-10 55L-17 63L24 87M-30 70L-19 109"/>
      <path fill="#ecb27f" d="M123 25L139 16L169 7Q178 7 174 13L153 22Q165 24 154 36L141 38L130 45Z"/>
      <path fill="#496d6d" d="M-19 70Q-5 56 18 67L67 72L122 21L137 44L85 101Q80 108 62 108L-2 101"/>
      <path fill="#34495a" d="M-33 -12Q-40 -35 -10 -40Q12 -44 24 -28L36 -19H-7Z"/>
    </g>
    <path fill="#fff9e8" d="M112 105H306Q319 105 319 119V158Q319 171 306 171H213L183 197L190 171H112Q99 171 99 158V119Q99 105 112 105Z"/>
    <text x="209" y="132" text-anchor="middle" fill="#233847" stroke="none" font-size="17" font-weight="700">Oni celują w naszą<tspan x="209" dy="22">dzielnicę!</tspan></text>`) +
  frame(2,'Analityk przy biurku dzieli mapę Londynu na kwadraty za pomocą linijki.', `
    <path fill="#d8c8a9" stroke="none" d="M0 0H330V340H0Z"/>
    <g transform="translate(153 7) scale(.51 .73)">${skyline.slice(0,skyline.indexOf('<g transform="translate(178'))}</g>
    <path stroke="#55483d" stroke-width="7" d="M152 4H325V168H152ZM238 5V167M153 85H325M142 170H330"/>
    <path fill="#8f674c" d="M0 34H108V156H0Z"/>
    ${repeat(5,20,'<path fill="#547779" d="M4 50H19V108H4Z"/><path stroke="#f6db95" d="M7 59H16M7 96H16"/>')}
    <path d="M0 110H108"/>
    <path fill="#aa7752" d="M0 210H330V340H0Z"/>
    <g transform="translate(114 116) rotate(25) scale(1.38)">${face}
      <circle cx="16" cy="0" r="9"/><path d="M7 -2L-10 -4"/>
    </g>
    <path fill="#45646a" d="M0 321V194Q7 148 76 139L114 174L149 231L59 286Z"/>
    <path fill="#ffefd0" d="M75 132L118 170L109 198L61 148Z"/>
    <path fill="#fff0cb" d="M53 322L161 221L329 235V326Z"/>
    <g transform="matrix(1 .05 -.83 .8 171 232)" stroke-width="1">
      <path stroke="#84adb4" stroke-width="8" d="M0 50Q28 9 69 44T151 52"/>
      ${repeat(10,16,'<path d="M0 0V96"/>')}
      <path d="M0 0H144M0 16H144M0 32H144M0 48H144M0 64H144M0 80H144M0 96H144"/>
    </g>
    <g transform="translate(101 268) rotate(4)">
      <path fill="#e8b05d" d="M0 0H177V16H0Z"/>
      ${repeat(21,8,'<path d="M8 1V6" stroke-width="1.6"/>')}
    </g>
    <path fill="#ecb27f" d="M132 274L156 260Q166 259 187 270L201 282Q201 290 189 286L172 281L150 295Z"/>
    <path fill="#557b7b" d="M16 192Q46 162 65 205L89 246L141 266L152 296L78 293Q54 291 45 271L19 230"/>
    <path fill="#ecb27f" d="M135 203L170 211L199 200L220 213L224 234L210 243L200 224L178 241L145 236Z"/>
    <path fill="#f3bf60" d="M191 171L197 169L224 253L224 263L218 254Z"/>
    <path fill="#ecb27f" d="M188 224Q211 208 217 217L223 231Q220 239 212 228L202 236"/>
    <path fill="#45646a" d="M110 174L154 202L160 237L135 246L119 224"/>
  `);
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
    const hair=judge?'#879293':'#5d3830', skin=judge?'#edb282':'#cc885d';
    return `<g transform="${judge?'translate(121 64)':'translate(218 64) scale(-1 1)'}">
      ${judge?'':'<path fill="#50332f" d="M-17 -17Q-50 -19 -44 19L-54 57Q-31 70 -12 43Z"/>'}
      <path fill="${judge?'#30394b':'#327b7b'}" d="M-63 116L-55 65Q-52 46 -20 38H13Q45 44 51 77L60 116Z"/>
      <path fill="${skin}" d="M-16 17V42L5 61L16 43V16Z"/>
      <path fill="#fff5df" d="M-20 35L5 56L17 36L26 45L9 99L-30 45Z"/>
      ${judge?`<path fill="#815080" d="M-22 48L4 57L23 47L30 110H-23Z"/>
        <path stroke="#ebbe63" stroke-width="5" d="M-35 45Q-25 79 4 88Q29 80 35 51"/>
        <circle cx="4" cy="89" r="9" fill="#ebbe63"/>`:
        '<path d="M-26 44L-2 65L5 56L15 65L24 45M5 56V109"/>'}
      <g class="court-head">
        <path fill="${skin}" d="M-22 -15Q-11 -37 20 -24L27 -11L28 0L37 11L28 13Q28 33 14 33L-7 29L-22 14Z"/>
        <path fill="${hair}" d="${judge?'M-19 20Q-41 0 -29 -22Q-24 -35 2 -35Q23 -34 26 -20L-2 -18L-9 4L-17 -2Z':'M-20 23Q-42 2 -31 -20Q-26 -37 -1 -37Q26 -37 31 -12Q6 -12 -3 -20L-10 5L-18 2Z'}"/>
        <path fill="${skin}" d="M-10 5Q-21 -7 -19 6Q-18 14 -11 14"/>
        <circle cx="16" cy="2" r="2.8" fill="#20394e" stroke="none"/>
        <path d="M9 -7L20 -6M15 22L26 21"/>
        ${judge?'<circle cx="17" cy="3" r="10"/><path d="M7 1L-10 -3M27 1H30"/>':'<circle cx="-14" cy="16" r="4" fill="#f7cf71"/>'}
      </g>
    </g>`;
  }
  const bench = `
    <path fill="#a56542" d="M-2 166H332V230H-2Z"/>
    <path fill="#e1a962" d="M-2 183H332V193H-2Z"/>
    <path fill="#30394b" d="M72 124Q57 131 60 167Q61 179 78 179H128V155H91L94 141"/>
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
    <path fill="#327b7b" d="M265 125Q285 144 274 171Q270 180 253 180H210V157H243L242 139"/>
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
    frame.insertAdjacentHTML('beforeend',`<svg viewBox="0 0 330 230" aria-hidden="true" fill="none" stroke="#20394e" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">
      ${i?lab:courtroom}${portrait(!i)}${i?desk:bench}</svg>`);
    root.append(frame);
  });
}
