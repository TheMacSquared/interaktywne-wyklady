// Panoramy wykładu 09. Stały kadr 900 × 180, bez zewnętrznych zasobów.
window.f9Story = function (id, frame = 0) {
  if (frame === 1 && id !== "P14" && id !== "P17") return "";
  if (id === "P17" && frame !== 1) return "";
  const repeat = (n, dx, draw) => Array.from({length:n}, (_,i) =>
    '<g transform="translate('+i*dx+' 0)">'+draw(i)+'</g>').join('');
  const framed = (label, body) => '<svg role="img" aria-label="'+label+'" viewBox="0 0 900 180" style="display:block;width:100%;margin:0 auto 1em" stroke="#243d50" stroke-width="2.4" stroke-linejoin="round" stroke-linecap="round" fill="none">'+body+'</svg>';
  const room = '<path fill="#dcebe6" stroke="none" d="M0 0H900V180H0Z"/>'+
    repeat(10,95,()=>'<path stroke="#b7cfc9" d="M40 0V180"/>')+
    '<path fill="#93b9bd" stroke="none" d="M0 116H900V180H0Z"/>'+
    repeat(3,315,()=>'<path fill="#fffdf1" stroke="#aec9c7" d="M47 0H219L212 10H54Z"/>');
  // Portret z profilu. Kierunek spojrzenia wyznacza oś sceny.
  function worker(x,y,scale,coat,cap,skin="#edb178") {
    return '<g transform="translate('+x+' '+y+') scale('+scale+' '+Math.abs(scale)+')">'+
      '<path fill="'+coat+'" d="M-50 150L-43 92Q-40 70-12 64H6Q35 72 43 150Z"/>'+
      '<path fill="'+skin+'" d="M-13 67L-13 43Q-32 31-20 11L16 9Q24 13 24 28L31 38L25 40Q26 57 16 57L7 56V71L1 81Z"/>'+
      '<path fill="#293d4d" d="M-12 51Q-36 37-29 12Q-21-9 10 1Q29 3 26 19Q10 19-1 14L-5 35Q-18 25-12 42Z"/>'+
      '<path fill="'+cap+'" d="M-31 24Q-39-5-7-7Q24-11 27 15L39 20L-6 18Z"/>'+
      '<path d="M-12-5Q3 1 4 17M12 26L19 25M18 48L24 47"/><circle fill="#243d50" cx="16" cy="31" r="1.5"/>'+
      '<path fill="#fff8dd" d="M-16 60L1 80L-10 88L-25 69ZM1 80L9 64L18 73L11 87Z"/>'+
      '<path d="M2 81L10 146M-33 92Q-19 85-11 104L-3 137"/>'+
      '<path fill="#fffdf4" d="M13 93H30V106H13Z"/><path d="M18 99H25"/></g>';
  }
  if (id === "P13" || id === "P14" || id === "P17") {
    const fan = (x, letter) => `<g transform="translate(${x} 84)">
      <rect x="-63" y="-58" width="132" height="123" rx="8" fill="#70949e" stroke="none"/>
      <rect x="-65" y="-61" width="130" height="122" rx="8" fill="#b5d3d5"/>
      <circle r="55" fill="#fff5d9"/><circle r="50" fill="#29475b"/>
      ${[0,120,240].map(a=>`<path transform="rotate(${a})" fill="#87c4c6" d="M0 0C-53-16-18-52 4-45Q30-36 0 0Z"/>`).join('')}
      <circle r="11" fill="#ffb747"/><circle r="4" fill="#fff5d9"/>
      <path d="M-56-51h1M55-51h1M-56 51h1M55 51h1" stroke-width="5"/>
      <path fill="#243d50" d="M-18 55H18V80H-18Z"/>
      <text y="74" text-anchor="middle" fill="#fff7df" stroke="none" font-size="18" font-weight="700">${letter}</text>
    </g>`;
    const crate = (x,y) => `<g transform="translate(${x} ${y})">
      <path fill="#935432" d="M0 0H142V60H0Z"/>
      ${repeat(4,32,i=>`<g transform="translate(7 5) rotate(${i%2?10:-8})" stroke="#675027" stroke-width="1.6">
        <path fill="#e1ae28" d="M0-22Q8-2 33-11Q15 20 0-22Z"/>
        <path fill="#ffda54" d="M4-24Q5-5 33-5Q7 17 1-23Z"/><path d="M2-22l-1-5M31-4l3-2"/>
      </g>`)}
      <path fill="#e1a15b" d="M0 6H142V27H0ZM0 32H142V55H0Z"/>
      <path fill="#f3c27b" d="M3 0H16V58H3ZM126 0H139V58H126Z"/>
      <path d="M10 12v1M132 12v1M10 45v1M132 45v1" stroke-width="4"/>
    </g>`;
    const cabinet =
      '<rect x="406" y="65" width="98" height="101" rx="5" fill="#638894" stroke="none"/>'+
      '<rect x="401" y="59" width="98" height="101" rx="5" fill="#a2c6cd"/>'+
      '<path fill="#e6efec" d="M407 65H489V154H407Z"/><path fill="#ffbc46" d="M449 72L424 113H474Z"/>'+
      '<path fill="#243d50" stroke="none" d="M449 82L439 98H447L444 109L459 91H451L455 82Z"/>'+
      '<path d="M482 95V110M436 144H462"/><text x="449" y="138" font-weight="700" font-size="22" text-anchor="middle" stroke="none" fill="#243d50">' + (id === 'P13' ? 'Z' : 'C') + '</text>';
    const crates = crate(-18,55)+crate(-18,114)+crate(55,135)+crate(768,48)+crate(768,107)+crate(711,137);
    if (id === "P17") {
      return framed("Technik odchodzi z kluczem. Ekspert z notesem wskazuje zamknięty zawór. Woda nie dociera do tryskacza.",
        room + '<path fill="#527484" d="M711 14H877V180H711Z"/><path fill="#fff2cb" d="M720 23H868V180H720Z"/>'+
        '<path fill="#a5c4cf" d="M720 23L806 42V180H720Z"/><path d="M782 73H796" stroke-width="6"/>'+
        '<path fill="#94b7c2" d="M376 180V97H580V137H556V121H400V180Z"/>'+
        '<path d="M388 179V109H451" stroke="#2d85ae" stroke-width="14"/><path fill="#fff" stroke="none" d="M382 156L388 144L394 156ZM415 103L427 109L415 115Z"/>'+
        '<path fill="#cee2e5" d="M550 133H586V144H550Z"/><path d="M556 144L568 162L580 144M553 162H583" stroke-width="4"/>'+
        '<path fill="#fffdf3" d="M296 55Q284 50 284 33Q284 6 324 6Q364 6 364 33Q364 60 324 60Q315 60 309 58L271 76Z"/>'+
        '<path fill="#589dc1" d="M324 15C320 24 311 31 311 38A13 13 0 0 0 337 38C337 31 328 24 324 15Z"/><path stroke="#bd3628" d="M307 49L341 16" stroke-width="5"/>'+
        '<g style="--upwr-ink:#243d50">'+window.lcF9.util.icon("valve",464,81,2.7)+'</g>'+
        crate(-23,65)+crate(-23,124)+crate(55,145)+
        worker(234,25,1.14,"#337677","#fff6d8")+
        '<path fill="#edb178" d="M283 128L371 73L385 61L421 60Q429 64 421 68L401 71L397 82L379 87L307 146Z"/>'+
        '<path fill="#337677" d="M250 115Q266 106 292 117L351 80L366 102L302 155Q289 164 261 153"/>'+
        '<g transform="translate(207 114) rotate(-13)"><rect width="57" height="75" rx="4" fill="#fff8de"/><path d="M10 15H47M10 24H43M10 33H45M10 42H30"/><path stroke-width="5" d="M8 0H48"/><path fill="#edb178" d="M-8 43Q16 32 19 41L9 47Q19 64-5 63Z"/></g>'+
        worker(699,28,1.08,"#517493","#f6ac39","#c78457")+
        '<path fill="#517493" d="M663 137Q670 118 685 135L704 153L746 132L757 151L710 178Q700 183 691 176L665 151"/>'+
        '<path fill="#345369" d="M741 133L750 128L763 150L754 155Z"/>'+
        '<g transform="translate(764 134) rotate(25) scale(-1 1)"><path fill="#c6dce1" d="M-5 33V-16Q-23-25-8-41V-27H8V-41Q23-25 5-16V33A5 5 0 0 1-5 33Z"/>'+
        '<path fill="#c78457" d="M10-7Q4-17-4-12L-11-8Q-15-6-13 0L-10 8Q-8 12-2 12H10L14 7V-2Z"/><path d="M-12-2L-5-4M-11 4L-4 2M0-6Q5-3 10-7" stroke-width="1.6"/></g>');
    }
    if (id === "P14") {
      const outage = frame === 1;
      const wire = "M420 60V40Q420 28 408 28H288Q275 28 275 40V55M480 60V40Q480 28 492 28H621Q635 28 635 40V68";
      const status = (x,y) => `<g transform="translate(${x} ${y})">
        <circle r="15" fill="${outage ? '#b53530' : '#24745f'}" stroke="#fff9e6"/>
        <path stroke="#fff" stroke-width="4" d="${outage ? 'M-6-6L6 6M-6 6L6-6' : 'M-7 0L-2 5L7-5'}"/></g>`;
      return framed(outage ? "Awaria wspólnego zasilania C. Nie działa ani czujka, ani tłumienie." :
        "Magazyn Bananpolu. Czujka dymu i układ tłumienia korzystają z jednej rozdzielnicy.",
        room + '<path fill="#688391" d="M0 0H900V10H0ZM0 10H36L0 46ZM900 10H864L900 46Z"/>'+
        `<path d="${wire}" stroke-width="10"/><path d="${wire}" stroke-width="5" stroke="${outage ? '#7a8994' : '#ffae36'}"/>`+
        '<path fill="#8ebacb" d="M216 61H334L327 84Q275 118 223 84Z"/><ellipse cx="275" cy="61" rx="59" ry="13" fill="#f3fbfd"/><ellipse cx="275" cy="61" rx="20" ry="6" fill="#78a8b8"/>'+
        repeat(8,10,()=>'<path d="M240 76V87" stroke-width="4"/>')+
        '<path fill="#a0bdc9" d="M584 73H900V93H584Z"/><path fill="#fff4d8" d="M607 66L663 102V66L607 102Z"/><rect x="610" y="52" width="50" height="13" rx="3" fill="#e57e43"/>'+
        '<path fill="#c1d9df" d="M573 73H599V104H573Z"/><path d="M576 104L586 129L596 104M574 129H598" stroke-width="4"/><path stroke="#d34d37" stroke-width="5" d="M586 108V120"/>'+
        cabinet + crates + status(329,94) + status(676,106) + status(497,69));
    }
    return framed("Dojrzewalnia bananów. Jedna rozdzielnica Z zasila wentylatory A i B.",room+
      '<path fill="#7499a4" stroke="none" d="M0 116H900V138H0Z"/>'+
      '<path d="M420 65V42Q420 32 410 32H380Q371 32 371 42V77H339M480 65V42Q480 32 490 32H520Q529 32 529 42V77H561" stroke-width="10"/>'+
      '<path d="M420 65V42Q420 32 410 32H380Q371 32 371 42V77H339M480 65V42Q480 32 490 32H520Q529 32 529 42V77H561" stroke="#ed8839" stroke-width="5"/>'+
      fan(276,"A")+fan(624,"B")+
      cabinet + crates);
  }
  if (id === "P21") {
    const nut = '<path fill="#efb967" d="M-4-4C-1-12 12-9 8-2C7 3 3 1 1 5C-3 13-14 5-9 0Z"/><path stroke-width="1.5" d="M-5 1L-2 4M2-5L5-2"/>';
    return framed("Prażalnia orzechów. Pracownik obserwuje temperaturę przy linii rozlewu masła orzechowego.",room+
      '<path stroke="#688c99" stroke-width="16" d="M0 49H163V0M503 0V36H722V103"/>'+
      '<path fill="#91b5bd" d="M97 180V59Q97 32 127 32H388Q430 32 430 77V180Z"/>'+
      '<path fill="#567789" d="M120 32H366Q315 55 334 150H90V68Q90 42 120 32Z"/>'+
      '<path fill="#f3ce8e" d="M38 12H196L148 85H89Z"/><path fill="#cf8652" d="M38 12H196L180 36H55Z"/>'+
      repeat(6,20,i=>'<g transform="translate(66 '+(19+i%2*6)+')">'+nut+'</g>')+
      '<circle cx="337" cy="99" r="69" fill="#e1eee8"/><circle cx="337" cy="99" r="55" fill="#243d50"/><circle cx="337" cy="99" r="45" fill="#d5693b"/>'+
      repeat(4,17,i=>'<g transform="translate(311 '+(96+i%2*12)+')">'+nut+'</g>')+
      '<path fill="#c6deda" d="M421 52H524V150H421Z"/><path fill="#294556" d="M435 66H510V107H435Z"/><path stroke="#ffc05e" d="M445 97L454 86L463 90L477 78L490 82L500 75"/><circle cx="451" cy="123" r="7" fill="#df6435"/>'+
      worker(787,28,-1.15,"#f8f6e8","#8fc8c6")+
      '<path fill="#405e70" d="M0 149H900V180H0Z"/>'+repeat(21,45,()=>'<circle cx="10" cy="164" r="9" fill="#a0c1c9"/>')+
      repeat(5,59,()=>'<g transform="translate(483 96)"><rect width="42" height="52" rx="8" fill="#c78440"/><path fill="#fff2cd" d="M0 15H42V44H0Z"/><rect x="-1" y="-3" width="44" height="10" rx="2" fill="#b64330"/><g transform="translate(21 29)">'+nut+'</g></g>'));
  }
  if (id === "P22") return framed("Na oddziale szpitalnym pielęgniarka przy łóżku pacjenta i wózek z lekami.",room+
    '<path fill="#fcfcf1" d="M25 25H212V104H25Z"/><path fill="#275161" d="M34 34H154V94H34Z"/><path stroke="#91e0bc" d="M40 67H66L74 57L82 81L92 43L101 68H119L127 61L134 67H147"/><path d="M170 44H198M170 54H185M120 104V180"/>'+
    '<path fill="#9fcdda" d="M632 18H877V121H632Z"/><path fill="#fdf5db" stroke="none" d="M638 104V73H688V53H746V97H816V70H870V110Z"/><path d="M758 18V121M632 62H877"/>'+
    '<path fill="#fffcf2" d="M139 176Q166 66 242 87L340 153V180Z"/>'+
    '<g transform="translate(251 116) rotate(-35)"><path fill="#d69870" d="M-34 7Q-38-31-5-31L10-27L22-35L25-24L42-14L39 12L9 26Z"/><path fill="#526477" d="M-3-31Q-43-42-43-4Q-39 25-5 22L-14 0Z"/><path d="M3-18L11-20M27-14L30-10"/></g>'+
    '<path fill="#8fc8cb" d="M235 180Q297 106 375 127L570 160V180Z"/><path fill="#f4fbf7" d="M275 139Q338 104 421 133L413 153Q331 122 281 161Z"/>'+
    worker(513,25,-1.18,"#46a2a3","#f6faf1","#ae694b")+
    '<path fill="#fff" d="M602 100H847V180H602Z"/><path fill="#7dafb9" d="M597 92H852V107H597Z"/><path d="M602 142H847M700 119H750M700 155H750"/>'+
    repeat(4,39,i=>'<rect x="628" y="58" width="26" height="34" rx="5" fill="#fff8e9"/><path fill="'+(i%2?'#378883':'#df7744')+'" d="M628 68H654V83H628ZM630 51H652V58H630Z"/>')+
    '<path stroke="#eef8fa" stroke-width="11" d="M78 180V151H425V180"/>');
  if (id === "P23") {
    function tank(x,y,s) {
      return '<g transform="translate('+x+' '+y+') scale('+s+')"><path fill="#ede8d6" d="M0 0H224V105Q112 137 0 105Z"/><path fill="#92afba" stroke="none" d="M150 3H223V104Q201 112 150 116Z"/><path stroke="#c86336" stroke-width="11" d="M1 42Q112 64 223 42"/><ellipse rx="112" ry="15" cx="112" fill="#fff4d9"/><path d="M25-8V-26H194V-8M25-17H194M65-26V-12M108-26V-15M154-26V-13M46 8V114M65 11V117"/>'+
        Array.from({length:10},(_,i)=>'<path d="M46 '+(15+10*i)+'l19 2"/>').join('')+'</g>';
    }
    return framed("Baza paliw o świcie. Wokół napełnianego zbiornika unosi się niska chmura oparów.",
      '<path fill="#aac6ce" stroke="none" d="M0 0H900V180H0Z"/><circle fill="#ffdda0" stroke="none" cx="737" cy="56" r="38"/><path fill="#678491" stroke="none" d="M0 66L128 83L306 73L562 95L900 61V180H0Z"/>'+
      tank(12,65,.72)+tank(685,79,.62)+tank(184,52,.93)+tank(433,43,1.05)+
      '<path fill="#fff7df" opacity=".75" stroke="none" d="M0 154Q120 129 310 150Q367 121 454 145Q522 116 585 136Q681 95 747 137Q821 110 900 141V180H0Z"/>'+
      '<path stroke-width="18" d="M0 168H505V137H537M900 164H621V135"/><path stroke="#e69552" stroke-width="12" d="M0 168H505V137H537M900 164H621V135"/>'+
      '<circle cx="112" cy="116" r="46" fill="#304e60"/><circle cx="112" cy="116" r="38" fill="#fff0cd"/><path stroke="#cb4a2e" stroke-width="7" d="M127 90Q140 96 142 112"/><path stroke-width="4" d="M112 116L91 97M112 85V90M82 116H87"/><circle cx="112" cy="116" r="5" fill="#304e60"/>');
  }
  if (id === "P26") return framed("Praktykant i recenzentka analizują szkic drzewa błędów w biurze magazynu.", room+
    '<path fill="#fdfaf0" d="M283 14H622V151H283Z"/><path d="M452 52V72H360V92M452 72H546V92M546 111V125H499V140M546 125H589V140"/><path fill="#ebae71" d="M409 26H495V52H409Z"/><path fill="#99c6ca" d="M502 89H588V111H502Z"/><circle cx="360" cy="102" r="17" fill="#c9e6db"/><circle cx="499" cy="140" r="12" fill="#c9e6db"/><circle cx="589" cy="140" r="12" fill="#c9e6db"/>'+
    worker(219,34,1.19,"#668e9d","#efad4a")+worker(684,25,-1.24,"#ce7750","#f7f0dd","#bc7e55")+
    '<path fill="#efae75" d="M615 146L509 103L494 84L467 78L473 90L493 96L497 111L598 172Z"/><path fill="#ce7750" d="M677 106L620 141L585 126L568 159L630 180L680 153"/><path fill="#5b7682" d="M0 162H490V180H0Z"/><path fill="#fff" d="M239 168L257 148L405 155L398 175Z"/><path stroke-width="5" d="M315 166L368 158"/>');
  return "";
};
