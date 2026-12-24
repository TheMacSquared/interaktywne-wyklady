// Wspólne elementy panoram Bananpolu.
function riskFactory() {
  const repeat = (n, dx, draw) => Array.from({length:n}, (_,i) =>
    '<g transform="translate('+i*dx+' 0)">'+draw(i)+'</g>').join('');
  const framed = (label, body) => '<svg role="img" aria-label="'+label+'" viewBox="0 0 900 180" style="display:block;width:100%;margin:0 auto 1em" stroke="#243d50" stroke-width="2.4" stroke-linejoin="round" stroke-linecap="round" fill="none">'+body+'</svg>';
  const room = '<g data-art-slot="factory"><g><path fill="#dcebe6" stroke="none" d="M0 0H900V180H0Z"/>'+
    repeat(10,95,()=>'<path stroke="#b7cfc9" d="M40 0V180"/>')+
    '<path fill="#93b9bd" stroke="none" d="M0 116H900V180H0Z"/>'+
    repeat(3,315,()=>'<path fill="#fffdf1" stroke="#aec9c7" d="M47 0H219L212 10H54Z"/>')+'</g></g>';
  // Portret z profilu. Kierunek spojrzenia wyznacza oś sceny.
  function worker(x,y,scale,coat,cap,skin="#edb178") {
    return '<g data-art-slot="worker" data-coat="'+coat+'" data-person="'+(cap==='#ffbd51'?2:1)+'" transform="translate('+x+' '+y+') scale('+scale+' '+Math.abs(scale)+')"><g>'+
      '<path fill="'+coat+'" d="M-50 150L-43 92Q-40 70-12 64H6Q35 72 43 150Z"/>'+
      '<path fill="'+skin+'" d="M-13 67L-13 43Q-32 31-20 11L16 9Q24 13 24 28L31 38L25 40Q26 57 16 57L7 56V71L1 81Z"/>'+
      '<path fill="#293d4d" d="M-12 51Q-36 37-29 12Q-21-9 10 1Q29 3 26 19Q10 19-1 14L-5 35Q-18 25-12 42Z"/>'+
      '<path fill="'+cap+'" d="M-31 24Q-39-5-7-7Q24-11 27 15L39 20L-6 18Z"/>'+
      '<path d="M-12-5Q3 1 4 17M12 26L19 25M18 48L24 47"/><circle fill="#243d50" cx="16" cy="31" r="1.5"/>'+
      '<path fill="#fff8dd" d="M-16 60L1 80L-10 88L-25 69ZM1 80L9 64L18 73L11 87Z"/>'+
      '<path d="M2 81L10 146M-33 92Q-19 85-11 104L-3 137"/>'+
      '<path fill="#fffdf4" d="M13 93H30V106H13Z"/><path d="M18 99H25"/></g></g>';
  }
    const fan = (x, letter) => `<g transform="translate(${x} 84)">
      <rect x="-63" y="-58" width="132" height="123" rx="8" fill="#70949e" stroke="none"/>
      <rect x="-65" y="-61" width="130" height="122" rx="8" fill="#b5d3d5"/>
      <circle r="55" fill="#fff5d9"/><circle r="50" fill="#29475b"/>
      <g class="factory-rotor">${[0,120,240].map(a=>`<path transform="rotate(${a})" fill="#87c4c6" d="M0 0C-53-16-18-52 4-45Q30-36 0 0Z"/>`).join('')}
      </g><circle r="11" fill="#ffb747"/><circle r="4" fill="#fff5d9"/>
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
    const panelBox = letter =>
      '<rect x="406" y="65" width="98" height="101" rx="5" fill="#638894" stroke="none"/>'+
      '<rect x="401" y="59" width="98" height="101" rx="5" fill="#a2c6cd"/>'+
      '<path fill="#e6efec" d="M407 65H489V154H407Z"/><path fill="#ffbc46" d="M449 72L424 113H474Z"/>'+
      '<path fill="#243d50" stroke="none" d="M449 82L439 98H447L444 109L459 91H451L455 82Z"/>'+
      '<path d="M482 95V110M436 144H462"/><text x="449" y="138" font-weight="700" font-size="22" text-anchor="middle" stroke="none" fill="#243d50">' + letter + '</text>';
    const crates = crate(-18,55)+crate(-18,114)+crate(55,135)+crate(768,48)+crate(768,107)+crate(711,137);
    const coolingRoom = () => room+
      '<path fill="#7499a4" stroke="none" d="M0 116H900V138H0Z"/>'+
      '<path d="M420 65V42Q420 32 410 32H380Q371 32 371 42V77H339M480 65V42Q480 32 490 32H520Q529 32 529 42V77H561" stroke-width="10"/>'+
      '<path d="M420 65V42Q420 32 410 32H380Q371 32 371 42V77H339M480 65V42Q480 32 490 32H520Q529 32 529 42V77H561" stroke="#ed8839" stroke-width="5"/>'+
      fan(276,"A")+fan(624,"B")+
      panelBox('Z') + crates;
  return {repeat, framed, room, worker, fan, crate, panelBox, crates, coolingRoom};
}
