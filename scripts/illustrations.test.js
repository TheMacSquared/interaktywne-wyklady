// Biblioteki SVG wykładów działają bez przeglądarki i bez zależności npm.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');
const source = ['posters','arcade','isometric','jrpg','assets','frames']
  .map(file => fs.readFileSync(path.join(__dirname,'../shared/illustrations',file+'.js'),'utf8')).join('\n');
const draw = vm.runInNewContext(source+'\nalternate');
const cases = ['badge','pad','warehouse','ice','bus','town','vehicle','worker','factory',
  'actor','profile','head','bust','body','liner','fan','stopped','sky'];
for(const artSlot of cases){
  test('SVG · '+artSlot,()=>{
    const variants=new Set();
    for(const style of 'BEFG'){
      const svg=draw(style,{artSlot,person:1,coat:'#674133',id:'s0-a'},'calm');
      assert.ok(svg.length>30);
      assert.doesNotMatch(svg,/undefined|NaN|Infinity|<script/);
      assert.equal((svg.match(/<g[ >]/g)||[]).length,(svg.match(/<\/g>/g)||[]).length);
      variants.add(svg);
      if(artSlot==='vehicle')assert.doesNotMatch(svg,/<text/);
      if(artSlot==='warehouse')assert.equal(svg.match(/Wszyscy na zewnątrz!/g).length,1);
      if(artSlot==='profile')assert.notEqual(draw(style,{artSlot,person:1,coat:'#674133'},'speaking'),svg);
    }
    assert.equal(variants.size,4);
  });
}

const renderFrame=vm.runInNewContext(source+'\nstoryFrame');
const scenes='s0-a s0-b s1-a s1-b s1-d s2-a s2-b s2-c s3-a s3-b s3-c s4-a s4-b s4-c s4-d s5-a s5-b s5-d s6-a s6-b s6-c s7-a s7-d s9-a s9-d h1-a h1-b h1-c h4-a h4-b h4-c h5-a h5-c h5-d h6-a h6-b h6-d h7-a h7-b h7-c h8-a h8-b h8-c h8-d h10-a h10-b h10-c'.split(' ');
const strips='ship school hotel pizza friends film lab phone course marks survey'.split(' ')
  .concat('outage offers load audit pair alert radar peel sensor gauge fork'.split(' ').map(id=>'plant-'+id));
const sample={querySelectorAll:sel=>sel==='text'?Array.from({length:26},(_,j)=>({textContent:String(j+1)})):[]};
for(const id of scenes.concat(strips.map(key=>'vista-'+key))){
  test('Kadry · '+id,()=>{
    const geometry=new Set();
    for(const style of 'BEFG'){
      const svg=renderFrame(style,id,sample);
      assert.ok(svg.length>100);
      assert.doesNotMatch(svg,/undefined|NaN|Infinity|<script/);
      assert.equal((svg.match(/<g[ >]/g)||[]).length,(svg.match(/<\/g>/g)||[]).length);
      geometry.add([...svg.matchAll(/ (?:d|x|cx|y|cy|width|height|transform)="[^"]*"/g)].join(''));
    }
    assert.equal(geometry.size,4);
  });
}

test('Styl ilustracji pozostaje poza silnikiem wykresów i paletą danych',()=>{
  const read=file=>fs.readFileSync(path.join(__dirname,'../shared',file),'utf8');
  for(const file of ['lc_charts.js','lc_stat_figures.js']){
    assert.doesNotMatch(read(file), /data-lc-art|\.lcArt\b/);
  }
  assert.doesNotMatch(read('illustrations/styles.css'), /--(?:chart|upwr)-[\w-]+\s*:|\.lc-(?:ec|sf)\b|\bsvg\b/);
});

test('Skrót zmienia tylko ilustracje, bez menu i bez powtórzeń przy przytrzymaniu',()=>{
  const read=file=>fs.readFileSync(path.join(__dirname,'../shared',file),'utf8');
  assert.doesNotMatch(read('lecture_layout.R'), /id = "lc-art"|lc-art-control/);
  const dataset={},saved=new Map();
  let press;
  const document={
    documentElement:{dataset,removeAttribute(){delete dataset.lcArt}},
    body:{append(){}},
    createElementNS:()=>({setAttribute(){},style:{}}),
    querySelectorAll:()=>[],
    addEventListener(type,fn){if(type==='keydown')press=fn}
  };
  vm.runInNewContext(source+'\n'+read('illustrations/styles.js'),{
    document, URLSearchParams, location:{search:''},
    localStorage:{getItem:k=>saved.get(k),setItem:(k,v)=>saved.set(k,v)},
    MutationObserver:class {observe(){} disconnect(){}}
  });
  const hotkey={target:{},code:'Digit7',ctrlKey:true,shiftKey:true,preventDefault(){}};
  for(const other of [{ctrlKey:false},{shiftKey:false},{altKey:true},{metaKey:true},{repeat:true},
    {isComposing:true},{defaultPrevented:true},{code:'Digit6'},{target:{isContentEditable:true}},
    {target:{closest:()=>true}}]){
    press({...hotkey,...other});
    assert.equal(saved.size,0);
  }
  for(const expected of 'BEFGA'){
    press(hotkey);
    assert.equal(dataset.lcArt||'A',expected);
    assert.equal(saved.get('lc-art'),expected);
  }
});
