// Pozycje otwarte do wspólnego przeglądu. Klucze są też adresami podglądu.
function reviewPoint(number, key, title) {
  return '';
}

function statsIcon(number, key, title, chapter) {
  if (number==='06' && key.startsWith('6B ·')) return 'student';
  if (number==='06' && key.startsWith('6C ·')) return 'apple';
  if (number==='06' && key.startsWith('6D ·')) return 'timerGear';
  if (number==='06' && key.startsWith('6E ·')) return 'plant';
  if (number==='07' && title.startsWith('Dwa kolokwia')) return 'student';
  const special = {
    '01/2.4':'palette','02/5.1':'quartet',
    '09/1.1':'survey','09/1.4':'house','09/1.7':'matrix','09/1.8':'school','09/1.9':'lab',
    '09/9.3':'matrix','09/2.1':'school','09/3.1':'survey','09/4.1':'penguin','09/5.1':'film',
    '09/6.1':'house','09/7.1':'survey','09/8.1':'lab','09/9.1':'student',
    '03/3.6':'v1','03/2.4':'bus','03/4.10':'bus','05/3.1':'alarm','05/1.1':'phone'
  };
  if (special[number+'/'+key]) return special[number+'/'+key];
  if (number==='11' && key==='Karta projektu') return {ch1:'school',ch2:'penguin',ch3:'ship'}[chapter];
  const topics = [
    [/tarantino|film/,'film'], [/hotel|pokoju|mieszka[nń]/,'house'], [/hemoglob|pacjent|laborator/,'lab'],
    [/tabel|macierz|krzyżow|tablic|struktura|podgląd danych|zestawienie/,'matrix'],
    [/korelac|regres|prosta|nachylen|zależnoś|reszt|rozrzut|dopasowanie|predykcj|model/,'scatter'],
    [/histogram|liczebnoś|częstoś|słupkow|frekwenc|odsetek|agregac/,'bars'],
    [/kwantyl|gęstoś|rozkład|skośno|kurtoz|normaln|poisson|symetr/,'curve'],
    [/przedział|precyzj|estym|ufnoś|błąd standard/,'interval'],
    [/decyzj|drzewo|etapy|przebieg|mapa|taksonomi/,'tree'],
    [/hipotez|założeni|sprawdź|ankiet|quiz|karta projektu/,'survey']
  ];
  return topics.find(([re])=>re.test(title.toLowerCase()))?.[1];
}

engravings.timerGear = '<g transform="translate(31 31)">'+
  Array.from({length:8},(_,i)=>`<path transform="rotate(${i*45})" d="M-4 -18V-25H4V-18" fill="var(--sea)"/>`).join('')+
  '<circle r="20" fill="var(--sea)"/><circle r="15" fill="var(--paper)"/><path d="M0 -11V0L8 4M-6 -29H6V-25H-6Z"/></g>';
engravings.apple = '<path fill="var(--upwr-accent)" d="M30 18C2 4 4 52 24 52Q30 49 37 52C57 52 62 4 30 18Z"/><path d="M30 20L27 5"/><path fill="var(--sea)" d="M30 14Q33 1 50 4Q45 18 30 14Z"/><path stroke="var(--paper)" d="M16 31Q16 25 21 24"/>';
engravings.quartet = [[6,4],[33,4],[6,30],[33,30]].map(([x,y]) =>
  `<g transform="translate(${x} ${y})"><path d="M0 0V21H22"/><path stroke="var(--upwr-accent)" d="M3 17L21 4"/></g>`
).join('');

engravings.palette = [
  '<path fill="var(--paper)" d="M37 5C17 1 3 14 3 31C3 48 20 57 33 51C42 47 28 39 36 34C41 30 55 38 57 26C59 15 49 7 37 5Z"/>',
  '<ellipse cx="22" cy="39" rx="5" ry="4"/>',
  ...[[12,27],[20,15],[34,13],[47,21]].map(([x,y]) =>
    `<circle data-paint="" cx="${x}" cy="${y}" r="5.3" stroke-width="1" fill="currentColor"/>`),
  '<path fill="var(--ink)" d="M40 43L57 13Q62 8 61 15L46 46Z"/>',
  '<path fill="var(--paper)" d="M39 42L44 34L50 37L46 46Z"/>',
  '<path fill="var(--ink)" d="M39 42Q46 41 46 47Q45 55 31 54C37 51 33 46 39 42Z"/>'
].join('');

Object.assign(motifs,{
  house:'<path fill="var(--sea)" d="M7 52V22L31 5L55 22V52Z"/><path fill="var(--paper)" d="M15 24H24V33H15ZM38 24H47V33H38ZM25 52V39H37V52Z"/><path d="M2 25L31 4L60 25"/>',
  film:'<path fill="var(--paper)" d="M4 8H58V48H4Z"/><path fill="var(--sun)" d="M25 19L40 28L25 37Z"/><path stroke-width="4" stroke-dasharray="4 5" d="M7 14H56M7 42H56"/>',
  matrix:'<path fill="var(--sea)" d="M5 7H57V20H5Z"/><path d="M5 20V49H57V20M5 34H57M22 20V49M40 20V49"/><path fill="var(--sun)" d="M22 34H40V49H22Z"/>',
  scatter:'<path d="M5 5V50H58M11 41L54 10"/><path stroke="var(--sea)" stroke-width="7" d="M13 30h.1M23 39h.1M30 19h.1M43 25h.1M49 8h.1"/>',
  bars:'<path fill="var(--sea)" d="M7 48V29H18V48M25 48V8H36V48M43 48V19H54V48"/><path d="M3 49H59"/>',
  lab:'<path fill="var(--paper)" d="M22 6H40V22L55 46Q57 51 51 51H11Q5 51 7 46L22 22Z"/><path fill="var(--sea)" d="M16 33H46L54 47H8Z"/><path d="M17 6H45M30 15H39"/>',
  alarm:'<ellipse cx="31" cy="21" rx="27" ry="12" fill="var(--paper)"/><path fill="var(--sea)" d="M4 21Q31 44 58 21L52 37Q31 53 10 37Z"/><path d="M23 33V42M31 34V44M39 33V42"/>'
});

function selectStatsPanel(panel, number, key, title, chapter, label) {
  const netScene = number === '04' && panel.querySelector('#ch2_siatka');
  const chapterSixScene = number === '06' && /^6[B-E] ·/.test(key);
  const exams = number === '07' && panel.querySelector('#ch1_sc_rtm');
  const slope = number === '07' && panel.querySelector('#ch1_sc_slope');
  const approvedB = slope || exams || chapterSixScene || netScene || (number === '00' && key === '3.2');
  const variant = !approvedB && panel.querySelector('.lc-sc,.lc-exp') ? 'A' : 'B';
  panel.dataset.point = slope ? 'nachylenie' : exams ? 'kolokwia' : netScene ? 'siatka' : chapterSixScene ? key.slice(0,2) : key;
  panel.classList.add('st-model','st-selected');
  panel.dataset.design = panel.dataset.st = variant;
  const caption = panel.querySelector(':scope > .lc-figure-panel-title,:scope > h4,:scope > h3');
  const header = panel.querySelector('.lc-stepper-head');
  const art = illustration(number,key,title,chapter,variant);
  if (caption) {
    const heading = document.createElement('div');
    heading.className='st-heading';
    heading.innerHTML=art;
    caption.before(heading);
    heading.append(caption);
  } else if (header) header.insertAdjacentHTML('afterbegin',art);
  if (number==='03' && key==='3.6') {
    const chart = panel.querySelector('#s3p_3a .lc-sf-chart');
    const stage = document.createElement('div');
    stage.className = 'st-london-stage';
    stage.innerHTML = londonScenes();
    chart.before(stage);
    stage.append(chart);
  }
  if (number==='05' && key==='1.3') courtScenes(panel);
  const scene = statsPanorama(number, key, chapter);
  if (scene) panel.querySelector('.st-heading')?.insertAdjacentHTML('afterend',scene);
  if (number==='02' && scatterData[key]) {
    const img=panel.querySelector('img');
    if (img) img.outerHTML=scatterArt(key,scatterData[key],variant);
    if (key === '5.1') {
      panel.querySelector('.st-heading').insertAdjacentHTML('beforeend', `
        <button type="button" class="st-quartet-toggle" aria-expanded="false"
                aria-label="Pokaż obserwacje" title="Pokaż obserwacje">
          <svg aria-hidden="true" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round">
            <path d="M2 12Q12 -3 22 12Q12 27 2 12Z"/>
            <circle cx="12" cy="12" r="3.3"/>
            <path class="st-eye-slash" d="M3 3L21 21"/>
          </svg>
        </button>`);
    }
  }
  adaptLists(panel,variant,number==='10' && key==='4.1' ? 'Karta projektu' : label);
}

function startStats() {
  document.querySelectorAll('#ch9 .ddm').forEach(bindDatasetMap);
  bindFolds(document);
  const toggle = document.querySelector('.st-quartet-toggle');
  if (toggle) {
    const grid = toggle.closest('.lc-figure-panel').querySelector('.st-quartet');
    const descriptions = ['Rozrzut wokół prostej', 'Punkty na łuku', 'Prosta z jedną obserwacją odstającą', 'Dziesięć punktów w pionie i jeden daleko po prawej'];
    const charts = [...grid.querySelectorAll('svg')];
    const labels = charts.map(chart=>chart.getAttribute('aria-label'));
    toggle.addEventListener('click', () => {
      const shown = grid.classList.toggle('is-revealed');
      toggle.setAttribute('aria-expanded', String(shown));
      toggle.title = shown ? 'Ukryj obserwacje' : 'Pokaż obserwacje';
      toggle.setAttribute('aria-label', toggle.title);
      charts.forEach((chart,i)=>chart.setAttribute('aria-label', labels[i] + (shown ? '. ' + descriptions[i] : '')));
    });
  }
  for (const panel of document.querySelectorAll('.st-selected')) {
    if (panel.querySelector('#ch1_tabela')) drawStudent(panel,panel.dataset.st);
    styleScenes(panel,panel.dataset.st);
  }
  const point=new URLSearchParams(location.search).get('punkt');
  if (point) {
    const panel=[...document.querySelectorAll('[data-review],.st-selected[data-point]')].find(el=>(el.dataset.review || el.dataset.point)===point);
    if (panel) requestAnimationFrame(()=>requestAnimationFrame(()=>panel.scrollIntoView({block:'start'})));
  }
}

function bindDatasetMap(map) {
  const notes = {
    '02':'Każdy z 420 wierszy opisuje jeden okręg szkolny. Możemy porównywać okręgi, a wnioski odnoszą się do całych okręgów.',
    '03':'Odpowiedziało ośmioro znajomych. Po podziale na grupy zostaje po kilka osób, więc oszacowania są mało precyzyjne.',
    '04':'Braki dotyczą tylko 3,2% obserwacji. Po pominięciu niepełnych wierszy nadal możemy porównać gatunki.',
    '05':'Zdarzenia z tego samego filmu są ze sobą powiązane. Gdy przypiszemy każdemu filmowi jeden wiersz, zostanie tylko siedem obserwacji.',
    '06':'Goście wystawili niemal identyczne oceny. Tak małe zróżnicowanie utrudnia sprawdzenie, od czego zależy ocena hotelu.',
    '07':'Uczestnicy różnie rozumieli pytania. Niektórych odpowiedzi brakuje, a innych nie da się jednoznacznie przypisać do wspólnych kategorii.',
    '08':'Porównujemy wyniki z dokumentacją. Poprawiamy potwierdzone błędy przepisywania i zachowujemy nietypowe, ale prawdziwe pomiary.',
    '09':'Odpowiedzi są spójnie zakodowane. Ostrożności wymaga porównanie roczników, bo z piątego roku odpowiedziało tylko sześć osób.'
  };
  map.setAttribute('role','group');
  map.setAttribute('aria-label','Zbiory i problemy. Wybierz zbiór, aby rozwinąć uzasadnienie.');
  const headers = [...map.querySelectorAll('.ddm-ph')];
  const rows = [...map.querySelectorAll('.ddm-row:not(.ddm-head)')];
  const cells = rows.map(row=>[...row.querySelectorAll('.ddm-cell')]);
  const labels = headers.map(h=>h.querySelector('.ddm-ps').textContent);
  let hover = null, focus = null, pinned = null;
  function paint() {
    const active = hover || focus || pinned;
    const r = rows.indexOf(active), c = headers.indexOf(active);
    headers.forEach((h,j)=>{
      h.classList.toggle('ddm-lit', j===c || !!cells[r]?.[j].firstElementChild);
      h.setAttribute('aria-pressed',String(h===pinned));
    });
    rows.forEach((row,i)=>{
      row.classList.toggle('ddm-lit', i===r || !!cells[i][c]?.firstElementChild);
      cells[i].forEach((cell,j)=>cell.classList.toggle('ddm-track',j===c));
    });
  }
  function bind(el, action) {
    el.tabIndex=0;
    el.setAttribute('role','button');
    el.onpointerenter=e=>{if(e.pointerType==='mouse'){hover=el;paint();}};
    el.onpointerleave=()=>{hover=null;paint();};
    el.onfocus=()=>{if(el.matches(':focus-visible')){focus=el;paint();}};
    el.onblur=()=>{focus=null;paint();};
    el.onclick=()=>{action();paint();};
    el.onkeydown=e=>{
      if(e.key==='Enter'||e.key===' '){e.preventDefault();el.click();}
    };
  }
  headers.forEach(h=>bind(h,()=>{pinned=pinned===h?null:h;}));
  rows.forEach((row,i)=>{
    const name=row.querySelector('.ddm-name'), num=name.querySelector('.ddm-ch');
    const id=num.textContent.trim(), key=Number(id)+'.1', chapter='ch'+Number(id);
    const issues=cells[i].map((cell,j)=>cell.firstElementChild ?
      labels[j]+(cell.querySelector('.ddm-ring')?' (drobny problem)':' (poważny problem)'):'').filter(Boolean);
    row.setAttribute('aria-label',[name.textContent.trim(),...issues,row.querySelector('.ddm-chip').textContent].join(', '));
    num.insertAdjacentHTML('afterend',illustration('09',key,'',chapter,'B'));
    const detail=document.createElement('div');
    detail.className='ddm-detail';
    detail.id='ddm-note-'+id;
    detail.hidden=true;
    detail.innerHTML=statsPanorama('09',key,chapter)+'<span>'+notes[id]+'</span>';
    row.after(detail);
    row.setAttribute('aria-controls',detail.id);
    row.setAttribute('aria-expanded','false');
    bind(row,()=>{
      pinned=null;
      detail.hidden=!detail.hidden;
      row.setAttribute('aria-expanded',String(!detail.hidden));
    });
  });
  paint();
}
