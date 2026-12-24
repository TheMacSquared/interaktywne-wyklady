// Ręcznie rysowane winiety. Bez osi i wartości, żeby nie sugerowały wyniku.
const motifs = {
  student: '<path fill="var(--sea)" d="M12 52Q13 34 31 33T51 52Z"/><path fill="var(--paper)" d="M25 31L31 46L38 31"/><ellipse cx="31" cy="24" rx="11" ry="13" fill="var(--sun)"/><path fill="var(--ink)" d="M18 22V12H44V22Q29 15 18 22M4 13L31 3L59 13L31 20Z"/><path d="M54 15V31M52 32L54 28L56 32M27 27h.5m7 0h.5"/>',
  tea: '<path fill="var(--sun)" d="M9 22H46Q45 48 28 48T9 22Z"/><ellipse cx="27.5" cy="22" rx="18.5" ry="4" fill="var(--ink)"/><path d="M46 26C62 20 60 39 42 39M5 48Q30 56 56 48M22 14C28 9 17 10 23 3M32 13C38 9 27 9 33 3"/>',
  phone: '<rect x="15" y="3" width="31" height="50" rx="6" fill="var(--sea)"/><path fill="var(--paper)" d="M19 11H42V43H19Z"/><path d="M28 48h5M8 18Q3 25 8 32M53 18Q58 25 53 32"/><path fill="var(--sun)" d="M24 18H48V30H36L30 35V30H24Z"/>',
  dice: '<path fill="var(--paper)" d="M6 15L30 3L55 15V41L31 54L6 41Z"/><path fill="var(--sun)" d="M6 15L31 28V54L6 41Z"/><path fill="var(--sea)" d="M31 28L55 15V41L31 54Z"/><path stroke-width="5" d="M30 15h.1M14 26h.1M23 41h.1M38 31h.1M48 26h.1M38 43h.1M48 38h.1"/>',
  school: '<path fill="var(--sun)" d="M5 51V24H56V51ZM22 51V15L31 7L40 15V51"/><path fill="var(--sea)" d="M2 24L9 16H21L31 5L41 16H52L59 24H40V18L31 10L22 18V24ZM26 51V36H36V51"/><circle fill="var(--paper)" cx="31" cy="24" r="5"/><path d="M12 30v5m5-5v5m-5 5v5m5-5v5M46 30v5m5-5v5m-5 5v5m5-5v5"/>',
  penguin: '<path fill="var(--sun)" d="M29 46L9 51Q9 55 31 52Q50 55 50 51L34 46M39 13L57 18L38 21"/><path fill="var(--ink)" d="M16 20Q16 3 31 3Q44 3 44 19L50 40Q45 38 42 32Q46 51 30 50Q14 51 16 32L7 41Q6 31 16 20Z"/><path fill="var(--paper)" d="M42 13Q30 9 29 21C15 30 18 49 32 49Q45 49 41 29Z"/><circle cx="35" cy="12" r="2" fill="var(--paper)" stroke="none"/>',
  ship: '<path fill="var(--sun)" d="M15 24V10H21V24M25 24V10H31V24M35 24V10H41V24M45 24V10H51V24"/><path fill="var(--paper)" d="M9 33V23H54V33Z"/><path fill="var(--sea)" d="M2 30H60L49 45H12Z"/><path d="M3 49q6 5 12 0t12 0t12 0t12 0t10 0M14 26h36M15 36h1m8 0h1m8 0h1m8 0h1"/>',
  plant: '<path fill="var(--sea)" d="M31 37Q8 38 6 13Q29 14 31 37M31 28Q33 4 55 5Q54 28 31 28"/><path d="M31 46V27L46 14M31 37L15 22"/><path fill="var(--sun)" d="M4 51Q29 34 57 51Z"/>',
  clock: '<circle cx="31" cy="31" r="21" fill="var(--sea)"/><circle cx="31" cy="31" r="16" fill="var(--paper)"/><path d="M31 31L40 23M31 31V19M31 10V4M26 4H36M46 16L51 11"/><circle cx="31" cy="31" r="3" fill="var(--sun)"/>',
  survey: '<rect x="12" y="8" width="38" height="45" rx="4" fill="var(--paper)"/><rect x="22" y="3" width="18" height="10" rx="3" fill="var(--sun)"/><path d="M19 22l3 3 5-6M31 22h12M19 32l3 3 5-6M31 32h12M19 42h7M31 42h12"/><path fill="var(--sea)" d="M35 50L37 42L54 25L59 30L42 47Z"/>',
  lens: '<path d="M37 34L56 50" stroke-width="8"/><circle cx="25" cy="23" r="19" fill="var(--sea)"/><circle cx="25" cy="23" r="15" fill="var(--paper)"/><path d="M18 27l5-9 5 6 5-7" stroke-width="3"/><circle cx="33" cy="17" r="3" fill="var(--sun)"/>',
  scale: '<path fill="var(--sun)" d="M1 34Q13 51 25 34ZM37 34Q49 51 61 34Z"/><path d="M13 13L2 34M13 13L24 34M49 13L38 34M49 13L60 34M7 13H55M31 7V48M18 50H44"/><circle fill="var(--sea)" cx="31" cy="13" r="5"/>',
  tree: '<path d="M31 15V26M10 38V26H52V38M31 26V38"/><rect x="21" y="3" width="20" height="13" rx="3" fill="var(--sun)"/>'+[2,23,44].map(x=>'<rect x="'+x+'" y="37" width="16" height="14" rx="3" fill="var(--sea)"/>').join(''),
  interval: '<path d="M5 45H57M9 40V50M31 40V50M53 40V50M9 14H40M9 9V19M40 9V19M19 29H52M19 24V34M52 24V34"/><circle cx="24" cy="14" r="5" fill="var(--sea)"/><circle cx="35" cy="29" r="5" fill="var(--sun)"/>',
  curve: '<path fill="var(--sea)" d="M2 45C21 45 18 8 31 8S41 45 60 45Z"/><path d="M31 4V51" stroke-dasharray="3 4"/><path fill="var(--sun)" d="M44 31Q50 45 60 45H44Z"/>',
  bus: '<rect x="3" y="12" width="56" height="33" rx="7" fill="var(--sun)"/><path fill="var(--paper)" d="M4 20H58V32H4ZM18 20V32M31 20V32M44 20V32"/><circle cx="15" cy="45" r="6" fill="var(--ink)"/><circle cx="47" cy="45" r="6" fill="var(--ink)"/>'
};
function illustration(number, key, title, chapter, variant) {
  const subject = title.toLowerCase();
  const topics = [
    [/pingwin|adelie|gentoo/,'penguin'],[/titanic/,'ship'],[/herbat|mlek/,'tea'],
    [/student|egzamin|absolwen/,'student'],[/telefon/,'phone'],[/autobus|tras[ayę]|mandat/,'bus'],
    [/kost|rzut|monet/,'dice'],[/roślin|polet/,'plant'],[/drzew/,'tree'],
    [/szkoł|klas[ya]|caschools|uczn/,'school'],[/ankiet|kwestion|raport|zestawieni/,'survey'],
    [/czas|godzin|minut|czeka/,'clock'],[/przedział|ufnoś/,'interval'],[/rozkład|normaln|histogram/,'curve'],
    [/porówn|różni|średni|median/,'scale']
  ];
  const stats = {'00':'student','01':'scale','02':'lens','03':'dice','04':'interval',
    '05':'scale','06':'lens','07':'lens','09':'survey','10':'school',
    '11':({ch1:'school',ch2:'penguin',ch3:'ship'})[chapter]};
  const name = number.startsWith('R') ? riskSubject(number,subject) : statsIcon(number,key,title,chapter) ||
    topics.find(([test])=>test.test(subject))?.[1] || stats[number] || 'lens';
  const a = variant === 'A';
  return '<svg class="st-art" aria-hidden="true" viewBox="0 0 96 64">'+
    '<g data-art-slot="badge"><g>'+(a ? '<path fill="var(--sea)" opacity=".15" d="M2 44Q4 17 30 13T84 17Q99 26 86 48T26 58Z"/><circle cx="74" cy="18" r="12" fill="var(--sun)"/>' :
    '<circle cx="48" cy="32" r="31" fill="var(--paper)" stroke="var(--ink)"/><circle cx="48" cy="32" r="27" stroke="var(--ink)" stroke-dasharray="1 3" fill="none"/>')+
    '</g></g><g fill="none" stroke="var(--ink)" stroke-width="2.1" stroke-linejoin="round" stroke-linecap="round" transform="'+
    (a?'translate(16 4)':'translate(26 12) scale(.71)')+'">'+(a ? motifs[name] : engravings[name] || motifs[name])+'</g></svg>';
}

// Drugi zestaw rysunków w stylu rycin liniowych.
const engravings = {
  penguin:'<path fill="var(--ink)" d="M37 5C52 8 47 28 56 41L45 37Q43 51 24 48L19 51H6L15 44Q9 21 24 17L11 12L27 10Q30 4 37 5Z"/><path fill="var(--paper)" d="M27 13Q41 11 31 26Q22 38 29 47Q11 46 16 28Q17 21 27 13Z"/><path d="M36 21Q30 35 48 41" stroke="var(--paper)"/><circle cx="32" cy="10" r="1.5" stroke="var(--paper)"/>',
  student:'<path fill="var(--paper)" d="M4 23Q18 19 31 27Q44 19 58 23V48Q44 44 31 52Q18 44 4 48Z"/><path d="M31 27V52M10 31l14 3M10 37l14 3M38 34l14-3M38 40l14-3"/><path fill="var(--sea)" d="M8 11L31 2L54 11L31 20Z"/><path d="M50 14V21"/>',
  school:'<path d="M4 50H58M9 45H53M14 41V22M25 41V22M37 41V22M48 41V22M8 18H54L31 4Z"/><circle cx="31" cy="12" r="2" fill="var(--ink)"/>',
  dice:'<g transform="rotate(-16 31 28)"><rect x="11" y="8" width="40" height="40" rx="6" fill="var(--paper)"/><path stroke-width="6" d="M20 17h.1M42 17h.1M31 28h.1M20 39h.1M42 39h.1"/></g>',
  tree:'<path d="M8 28H20L34 11H50M20 28L34 45H50M20 28H50"/><circle cx="8" cy="28" r="5" fill="var(--sea)"/>'+[11,28,45].map(y=>'<circle cx="50" cy="'+y+'" r="5" fill="var(--paper)"/>').join(''),
  fan:'<circle cx="31" cy="28" r="24"/><circle cx="31" cy="28" r="5" fill="var(--sun)"/>'+Array.from({length:8},(_,i)=>'<path d="M31 23Q44 17 35 8L45 15Q45 21 35 25Z" fill="var(--sea)" transform="rotate('+45*i+' 31 28)"/>').join(''),
  alarm:'<path d="M6 17Q31 -3 56 17M13 24Q31 9 49 24M20 31Q31 21 42 31M31 35V52M21 52H41"/><circle cx="31" cy="35" r="5" fill="var(--sea)"/>',
  clock:'<path d="M16 5H46M16 51H46M20 5C19 23 29 20 29 28S19 35 20 51H42C43 35 33 36 33 28S43 23 42 5Z"/><path d="M23 15H39L31 23ZM23 48L31 40L39 48Z" fill="var(--sun)"/><path d="M31 28V37" stroke-dasharray="1 3"/>',
  lens:'<path d="M9 49H52M33 8L43 14L30 35L20 29ZM35 5L45 11M17 37H34M39 21Q57 33 40 48H30"/><circle cx="39" cy="24" r="5" fill="var(--paper)"/>',
  scale:'<path d="M6 48V27a25 22 0 0 1 50 0V48ZM16 36H46M31 31L45 15M14 24L19 26M20 14L23 18M31 11V16M48 24L43 26"/><circle cx="31" cy="31" r="4" fill="var(--sea)"/>',
  survey:'<path fill="var(--paper)" d="M10 5H42L51 14V51H10ZM42 5V14H51"/><path d="M17 16H34M17 23H42M17 30H35M17 37H29M17 44H26"/><path fill="var(--sun)" d="M31 46L34 37L52 19L58 25L40 43Z"/>'
};
