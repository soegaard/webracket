const {chromium}=require('../../../.local-tools/node_modules/playwright');
const path=require('path'),assert=require('node:assert/strict');
(async()=>{
 const browser=await chromium.launch({executablePath:'/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',headless:true});
 try {
 const p=await browser.newPage({viewport:{width:1366,height:768}});
 const errors=[];p.on('pageerror',err=>errors.push(String(err)));await p.goto('file://'+path.resolve(process.argv[2]));
 const result=await p.evaluate(()=>{
 const check=(flag,msg)=>{if(!flag)throw Error(msg)};
 const keys=Object.keys(labels);
 check(metric==='sustained','default measure');
 check(med([1,0,9,4])===2.5,'even median');
 for(const r of rows){
   for(const k of keys){
     const x=data.cases[r.name][k].long_ms;
     check(x.length===3&&x.every(s=>s.length===36),'samples');
     const sorted=x.flatMap(l=>l.slice(24)).sort((a,b)=>a-b);
     check((sorted[17]+sorted[18])/2===r[k].sustained,'sustained median');
     check(x.flatMap(l=>l.slice(2,5)).sort((a,b)=>a-b)[4]===r[k].early,'matched early');
   }
 }
 let count=0;
 for(let i=1;i<16;i++){
   let group=keys.filter((k,j)=>i&(1<<j));
   if(group.length<2)continue;
   for(let b of group){
    chosen=group;base=b;metric='sustained';render();
    check(active.length===group.length&&active[0]===b,'wrong subset or base');
    check(document.querySelectorAll('#content tbody tr').length===86,'table count');
    check(document.querySelectorAll('#summary .stat').length===group.length,'cards');
    check(document.querySelector('#content thead th:nth-child(3)').textContent.includes(labels[b]),'baseline column');
    for(let k of active){
      const sum0=rows.reduce((v,r)=>v+r[k].sustained,0);
      check(Math.abs(total[k]-sum0)<1e-6,'total');
      if(k===baseline)continue;
      order='g'+k;dir=-1;selectRows();
      for(let j=1;j<focusRows.length;j++)check(focusRows[j-1][order]>=focusRows[j][order],'order');
      for(const row of focusRows)check(Math.abs(row[order]-100*(row[b]-row[k])/row[k])<1e-7,'delta');
    }
    count++;
   }
 }
 $('reset').click();
 for(let opt of $('group').options){
   $('group').value=opt.value;render();check(focusRows.length>0,'empty group '+opt.value);
 }
 $('reset').click();
 for(let m in metrics){
  metric=m;
  for(let view of (['sustained','early'].includes(m)?['table','charts','ranks','change']:['table','charts','ranks'])){
    mode=view;render();
    check(!/NaN|undefined|Infinity/.test($('content').innerText+$('summary').innerText),'nonfinite '+m);
    check($('content').querySelectorAll(view==='charts'?'.plot':'tbody tr').length===86,'86 rows');
  }
 }
 $('reset').click();return count;
 });
 console.log('verified selections',result,'and 32 metric views');
 await p.click('[data-mode=change]');
 await p.selectOption('#sort','deltahoot');
 assert.equal(await p.locator('#content tbody .timegain').count(),344);
 const orderOK=await p.evaluate(()=>focusRows.every((r,i)=>i===0||r.deltahoot>=focusRows[i-1].deltahoot));
 assert.ok(orderOK);
 await p.click('#fit');assert.equal(await p.locator('#compact').inputValue(),'gains');await p.click('#close');
 await p.click('[data-mode=table]');
 await p.click('#warmup summary');
 await p.selectOption('#inspect','lattice2');
 await p.selectOption('#scale','common');
 assert.equal(await p.locator('.curveRow').count(),4);
 await p.locator('#batch').press('Home');
 assert.equal(await p.locator('#batchNo').textContent(),'Batch 1');
 assert.equal(await p.locator('#probe-hoot').textContent(),await p.evaluate(()=>fmt(rows.find(r=>r.name==='lattice2').hoot.trace[0])+' ms'));
 await p.locator('#batch').press('End');
 await p.selectOption('#metric','early');
 assert.equal(await p.locator('#inspect').inputValue(),'lattice2');
 await p.selectOption('#metric','build');
 assert.equal(await p.locator('#warmup').isVisible(),false);
 await p.click('#reset');
 await p.click('[data-id=native]');await p.click('[data-id=chez]');await p.selectOption('#base','hoot');
 await p.selectOption('#sort','gweb');await p.fill('#search','sum1');
 assert.equal(await p.locator('#content tbody tr').count(),1);
 assert.equal(await p.locator('#summary .stat').count(),2);
 const [download]=await Promise.all([p.waitForEvent('download'),p.click('#csv')]);
 const csv=require('fs').readFileSync(await download.path(),'utf8');
 assert.equal(csv.trim().split('\n').length,3);assert.ok(csv.includes('sum1,')&&csv.includes('Hoot'));
 await p.click('#reset');
 await p.click('tbody tr:first-child .rowname');
 assert.equal(await p.locator('.detail .plot').count(),1);
 assert.equal(await p.locator('.detail .plotrow').count(),4);
 await p.click('tbody tr:first-child .rowname');
 assert.equal(await p.locator('.detail .plot').count(),0);
 await p.selectOption('#group','noLattice');assert.equal(await p.locator('#content tbody tr').count(),85);
 await p.click('#reset');
 for(let [width,height] of [[1440,900],[1366,768],[1024,768],[800,600],[390,844],[320,568]]){
  await p.setViewportSize({width,height});
  const summary=await p.evaluate(()=>{
    let issues=[];
    for(const m of ['sustained','early','run','size','build','allocated','objects']){
      metric=m;$('warmup').open=true;
      for(let v of (['sustained','early'].includes(m)?['table','charts','ranks','change']:['table','charts','ranks'])){
        mode=v;render();
        if(document.documentElement.scrollWidth>innerWidth)issues.push([v,m,document.documentElement.scrollWidth]);
      }
      if(innerWidth>=800){
       $('fit').click();
       for(const format of ['values','gains','ranks']){
       $('compact').value=format;fit();
       if($('overlay').scrollWidth>innerWidth||$('overlay').scrollHeight>innerHeight+1||[...$('grid').querySelectorAll('td,th')].some(x=>x.scrollWidth>x.clientWidth+1))issues.push(['fit',m,$('overlay').scrollHeight,$('grid').style.fontSize]);
       if($('grid').querySelectorAll('tbody tr').length!==86)issues.push(['rows',m]);
       }
       $('close').click();
      }
    }
    $('reset').click();return issues;
  });
  console.log(width,JSON.stringify(summary));if(summary.length)errors.push(width);
  if(width===1440||width===390){await p.waitForTimeout(100);await p.screenshot({path:__dirname+'/screen'+width+'.png'})}
 }
 await p.setViewportSize({width:1366,height:768});
 await p.click('#warmup summary');
 await p.locator('#warmup').scrollIntoViewIfNeeded();
 await p.waitForTimeout(150);await p.screenshot({path:__dirname+'/curves.png'});
 await p.click('#warmup summary');
 await p.click('#fit');await p.waitForTimeout(100);await p.screenshot({path:__dirname+'/compact.png'});
 await p.keyboard.press('Escape');
 await p.click('[data-mode=charts]');await p.waitForTimeout(100);await p.screenshot({path:__dirname+'/final-charts.png'});
 assert.deepEqual(errors,[]);
 console.log('PASS');
 }finally{await browser.close()}
})().catch(e=>{console.error(e);process.exit(1)});
