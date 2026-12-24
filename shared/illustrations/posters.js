// Plakaty z ograniczoną liczbą farb. Konstrukcja postaci z trójkątów i trapezów.
function posters({scene,moods,g,p,rect:r,rep,dot,type,l,screen,bg,tint}){
  const n='#142f31',t='#246466',h='#79a396',w='#f6e8bf',y='#f4aa2e',f='#c23d20',z='#ee9251';
  const lines=(x,top,count,width,step,clr)=>rep(count,j=>r(x,top+j*step,width,2,clr));
  function mask(j){
    const mood=moods[j];
    return p('M-54-36L-29-85L30-86L57-37L40 39L4 69L-40 44Z',z)+
      p('M-54-36L-17-55L-5 8L21 48L4 69L-40 44Z',t)+
      p('M-41-34L-12-54L-22 20L-12 44L-34 34Z',screen)+
      p('M4-36L18 6L-2 9Z',w)+p('M4-36L-2 9L-13 3Z',n)+
      p('M-35-25L-9-22L-21-15ZM14-22L43-30L25-15Z',n)+
      (mood==='worried'?l('M-37-29L-10-42M12-42L38-34',n,5):l('M-39-34L-12-34M14-35L41-36',n,5))+
      p(mood==='smile'?'M-14 19L22 15L5 31Z':mood==='speaking'?'M-7 16L15 17L11 38L-7 32Z':mood==='worried'?'M-11 30L3 15L23 24L3 22Z':'M-10 21H21V25H-10Z',mood==='speaking'?w:n)+
      (j===0?p('M-75 7L-71-83L-25-114L35-108L77-55L61 45L40 42L45-50L11-69L-39-40L-40 44Z',n):
       j===1?p('M-57-25L-72-87L-39-102L64-97L47-57L-42-66Z',n)+l('M-45-31H-10V-9H-40ZM12-32H46L42-10H13ZM-10-26H12',n,3):
       p('M-69-41L-47-94L-10-109L35-99L61-67L82-45Z',y)+p('M-65-43L-19-109H-8L-26-52L84-49V-40Z',f));
  }
  function faces(){
    return bg(t)+dot(380,140,186,y)+rep(3,j=>g(135+263*j,152,1,
      p('M-156 180L-114 117L-30 65V20H28V67L123 113L169 178Z',[f,n,w][j])+
      p('M-30 35L27 35L21 81L-10 113L-32 68Z',n)+p('M-35 63L-10 113L30 61L47 76L7 159L-48 83Z',j===2?t:w)+
      g(0,0,.98,mask(j),[-9,0,9][j]),-4));
  }
  function march(x,scale,color,angle){
    return g(x,281,scale,
      p('M-18-124L18-126L57-72L45-22L32-20L29-68L-5-86L-47-43L-80-17L-93-29Z',n)+
      p('M-82-36L-67-18L-86-3L-108-27ZM32-24H50L70-10H29Z',color)+
      p('M-18-129L-73-172L-54-194L1-167L42-183L65-224L73-215L57-158L14-139L25-107H-27Z',color)+
      p('M-27-110L-52-172L-2-148L14-139L-5-136Z',t)+
      p('M-8-158L-12-183L-23-213L7-227L26-214L29-190L40-183L24-182L21-168L4-165L3-155Z',n)+
      p('M-27-203L-12-225L18-228L46-207Z',color)+p('M65-224L64-242L77-248L77-220Z',n)+
      p('M-66-193L-92-149L-80-139L-47-178Z',n),angle);
  }
  function bodies(){
    return bg(w)+p('M0 0H436L139 320H0Z',t)+dot(582,132,119,y)+tint(.38,p('M0 0H264L0 287Z',screen))+
      p('M0 296L800 251V320H0Z',n)+march(212,.73,f,-8)+march(400,.97,f,-6)+march(613,1.04,t,-5);
  }
  function launch(){
    return bg(t)+dot(365,150,146,f)+tint(.32,dot(365,150,146,screen))+
      p('M0 0L393 249L0 127ZM800 79L316 246L800 154Z',h)+
      p('M0 255L800 223V320H0Z',n)+
      g(357,0,1,p('M-54 269L-27 122L-14 96L-8 66L0 8L8 66L14 96L27 122L54 269Z',w)+
        p('M0 8L8 66L14 96L27 122L54 269L9 269Z',n)+p('M-30 137H33V155H-34ZM-39 202H42V219H-41Z',n)+
        p('M-54 269L-22 251L-25 186ZM27 249L54 269L65 272L34 212Z',y)+
        rep(6,j=>g(-146,42+j*36,1,p('M0 0H61L0 38H61Z',n)+l('M0 0V37M61 0V37M0 0H61',w,4)))+
        l('M-85 81H-18M-85 120H-22M-85 197H-34',n,7))+
      lines(540,249,5,241,10,h)+type(100,300,'LC–34',37,w)+type(655,62,'APOLLO  1',39,w);
  }
  function cold(){
    const bird=(x,y0,q)=>g(x,y0,q,p('M-57-18L-19-159L14-183L44-167L32-116L59-47L29-9Z',n)+
      p('M31-121L54-55L27-12L0-16L-13-61Z',w)+p('M-14-127L-69-49L-11-83Z',t)+p('M37-165L81-151L37-149ZM-32-13L39-14L57 0H-19Z',f)+dot(24,-157,4,w));
    return bg(w)+dot(209,102,88,y)+p('M0 188L232 119L292 150L560 20L800 168V320H0Z',t)+
      p('M0 186L516 121L221 285L800 218V320H0Z',h)+lines(0,203,12,800,10,n)+
      p('M0 266L627 160L800 205L43 315Z',w)+bird(145,269,1.26)+bird(376,231,.94)+bird(562,197,.68);
  }
  function transit(){
    return bg(w)+p('M0 0H800L0 251Z',t)+dot(626,109,88,y)+lines(0,44,5,314,15,w)+
      p('M0 240L800 276V320H0Z',n)+p('M0 302L800 318L0 315Z',f)+
      p('M54 103L410 40L527 61V230L410 250L54 226Z',f)+
      p('M54 111L405 62V145L54 168Z',n)+p('M418 91L513 104V159L418 150Z',h)+
      p('M421 97L507 108L469 124L421 121Z',w)+p('M418 56L515 69V99L418 84Z',n)+type(465,86,'A',30,y)+
      rep(7,j=>r(94+j*45,108-6*j,7,58+3*j,w))+p('M53 178L408 150V166L53 191Z',y)+
      rep(2,j=>g(121+224*j,227+j*11,1,dot(0,0,25,n)+dot(0,0,13,w)+dot(0,0,7,t)))+
      r(421,183,94,32,n)+dot(438,199,9,w)+dot(498,199,9,w)+
      r(614,81,6,188,n)+dot(617,73,28,n)+type(617,84,'A',32,w)+
      g(0,60,1,p('M694 187L682 214H699L710 162L717 213H735L725 170L728 124L711 102L690 111Z',n)+dot(707,94,13,n)+r(667,132,28,47,f));
  }
  function blaze(){
    return bg(n)+dot(297,146,180,f)+tint(.32,dot(297,146,180,screen))+
      rep(7,j=>g(75+63*j,240,.9+j%3*.38,p('M-57 0L-54-150L-17-82L16-172L40 0Z',y)))+
      p('M0 197L197 127L459 217V320H0Z',n)+rep(4,j=>r(24+j*99,221,68,70,f)+p('M'+(30+j*99)+' 291l41-65 14 65Z',y))+
      g(610,176,1.55,p('M-104 117L-55 64H26L105 122Z',w)+g(0,0,-1,mask(2)))+
      r(0,13,170,54,n)+type(82,53,'POŻAR!',35,w);
  }
  function airflow(){
    return bg(w)+p('M0 0H215L477 320H0Z',f)+
      g(250,160,1,dot(0,0,142,n)+dot(0,0,128,t)+rep(3,j=>g(0,0,1,p('M-9 12L-66-84L10-122L49-90L18 9Z',w)+p('M-6 2L10-122L49-90Z',h),120*j))+dot(0,0,24,y))+
      lines(423,110,6,138,20,t)+g(666,160,1,dot(0,0,83,n)+rep(3,j=>g(0,0,1,p('M0 5L-28-58L23-64Z',w),120*j))+dot(0,0,11,f));
  }
  if(scene==='kit')return {mask,march};
  return ({face:faces,body:bodies,bus:transit,ice:cold,warehouse:blaze,pad:launch,fan:airflow})[scene]();
}
