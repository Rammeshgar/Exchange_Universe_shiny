'use strict';
// Offline browser-behaviour fixtures. No browser profile or transport is loaded.
const fs=require('node:fs'),path=require('node:path'),vm=require('node:vm'),assert=require('node:assert/strict');
const live=fs.readFileSync(path.join(__dirname,'guide-model.mjs'),'utf8').replace(/^export /gm,'')+'\n'+fs.readFileSync(path.join(__dirname,'interactive.js'),'utf8');
function fixture(reduced=false,view=''){
  let now=1700000000000,perf=1000; const frames=[],intervals=[],observers=[];
  const node=()=>({textContent:'',hidden:false,dataset:{},style:{},attrs:{},handlers:{},
    setAttribute(k,v){this.attrs[k]=String(v)},toggleAttribute(k,v){if(v)this.attrs[k]='';else delete this.attrs[k]},scrollIntoView(){this.scrolled=true},
    addEventListener(k,f){this.handlers[k]=f},querySelector(){return this.child||(this.child=node())},getBBox(){return {x:100,y:100,width:80,height:60}},getBoundingClientRect(){return {height:650}}});
  const ids={};for(const id of ['machine','detail-zoom','pause-illustration','part-description','connection','sample-time','cache-age','active-job','queue-count','history-count','refresh-state','auto-interval','observation','machine-readout','cache-sheets','live-drawer','live-latch','live-die','live-stem','example-paper','mode-live','mode-guide','guide-controls','guide-narrative','live-panel','mode-note','story-intro','step-title','step-screen','step-why','example-count','phase-announcement','guide-progress','guide-play','motion-note','guide-story','guide-replay'])ids[id]=node();
  ids['guide-playback']=node();
  const svg=node();ids.machine.querySelector=()=>svg;
  const parts=['cache','worker','queue','gate'].map(key=>Object.assign(node(),{dataset:{machinePart:key}}));
  const buttons=['cache','worker','queue','gate'].map(key=>Object.assign(node(),{dataset:{select:key}}));
  const cards=Array.from({length:8},(_,i)=>Object.assign(node(),{dataset:{queueCard:String(i)}}));
  const steps=Array.from({length:4},(_,i)=>Object.assign(node(),{dataset:{step:String(i)}}));
  const main=node(),docHandlers={},windowHandlers={},media={matches:reduced,addEventListener(){}};
  const parent={postMessage(){}};
  const document={body:{dataset:{}},hidden:false,getElementById:k=>ids[k],
    querySelector:s=>s==='main'?main:parts.find(n=>s.includes('"'+n.dataset.machinePart+'"')),
    querySelectorAll:s=>s==='[data-select]'?buttons:s==='[data-machine-part]'?parts:s==='[data-queue-card]'?cards:s==='[data-step]'?steps:[],
    addEventListener:(k,f)=>docHandlers[k]=f};
  class FixtureDate extends Date{static now(){return now}}
  const context={document,parent,URLSearchParams,window:{addEventListener:(k,f)=>windowHandlers[k]=f},location:{origin:'http://fixture.local',search:view?'?view='+view:''},
    performance:{now:()=>perf},Date:FixtureDate,LIVE_PROJECTION:{},translateAlong:(_p,v)=>JSON.stringify(v),matchMedia:()=>media,
    requestAnimationFrame:f=>{frames.push(f);return frames.length},setInterval:f=>{intervals.push(f)},
    IntersectionObserver:class{constructor(f){observers.push(f)}observe(){}},ResizeObserver:class{constructor(){}observe(){}}};
  vm.createContext(context);vm.runInContext(live,context,{timeout:1000});
  const snapshot={version:1,sampled_at:now/1000,cache_present:true,cache_warning:false,cache_age_seconds:600,
    attempt_age_seconds:600,observation_at:now/1000-600,queue_count:2,queue_cap:8,history_jobs:1,history_cap:3,
    active_type:'history',refresh_reason:'ready',cooldown_seconds:0,automatic_interval_seconds:86400};
  const message=(data,origin='http://fixture.local',source=parent)=>windowHandlers.message({data:{type:'exchange-anatomy',open:true,...data},origin,source});
  return {ids,svg,parts,buttons,cards,steps,frames,intervals,observers,context,snapshot,message,
    advance(ms){now+=ms;perf+=ms},step(){const f=frames.shift();if(f)f(perf)},visible(){observers[0]([{isIntersecting:true}])}};
}
function check(label,test){test();console.log('PASS:',label)}
check('dedicated guide preserves control position during inspection and replay',()=>{const f=fixture(false,'guide');f.buttons[1].handlers.click();f.ids['guide-replay'].handlers.click();assert.equal(f.ids.machine.scrolled,undefined);assert.equal(f.ids.machine.dataset.mode,'guide');assert.doesNotMatch(f.ids['mode-note'].textContent,/Live status is available/)});
check('About technical panel starts unknown, never a teaching animation',()=>{const f=fixture(false,'live');assert.equal(f.ids.machine.dataset.mode,'live');assert.equal(f.ids['active-job'].textContent,'Unknown');f.message({snapshot:f.snapshot});assert.equal(f.ids.machine.dataset.mode,'live');assert.equal(f.ids['active-job'].textContent,'Daily observations')});
check('standalone guide cannot pretend to be a connected live app',()=>{const f=fixture();assert.equal(f.ids['mode-live'].disabled,true);f.ids['mode-live'].handlers.click();assert.equal(f.ids.machine.dataset.mode,'guide');assert.match(f.ids['mode-note'].textContent,/not live/);assert.equal(f.ids['active-job'].textContent,'Unknown')});
check('cross-origin and unrelated-window messages ignored',()=>{const f=fixture();f.message({snapshot:f.snapshot},'http://other.local');assert.equal(f.ids['mode-live'].disabled,true);f.message({snapshot:f.snapshot},'http://fixture.local',{});assert.equal(f.ids['mode-live'].disabled,true)});
check('invalid counters ignored rather than fabricated',()=>{const f=fixture();f.message({snapshot:{...f.snapshot,queue_count:9}});assert.equal(f.ids['mode-live'].disabled,true)});
check('exact live waiting-card count and saved sheets',()=>{const f=fixture();f.message({snapshot:f.snapshot});f.ids['mode-live'].handlers.click();f.visible();f.step();assert.equal(f.cards.filter(n=>!Object.hasOwn(n.attrs,'hidden')).length,2);assert.equal(Object.hasOwn(f.ids['cache-sheets'].attrs,'hidden'),false)});
check('disconnect retains values but marks them last known',()=>{const f=fixture();f.message({snapshot:f.snapshot});f.ids['mode-live'].handlers.click();f.message({disconnected:true});assert.match(f.ids.connection.textContent,/Disconnected/);assert.match(f.ids['active-job'].textContent,/Last known/);assert.equal(f.ids['machine-readout'].textContent,'Live status unknown')});
check('watchdog invalidates stale live snapshots',()=>{const f=fixture();f.message({snapshot:f.snapshot});f.ids['mode-live'].handlers.click();f.advance(16000);f.intervals[0]();assert.equal(f.ids.machine.dataset.fresh,'false');assert.match(f.ids.connection.textContent,/old/)});
check('reduced motion settles without a continuous loop',()=>{const f=fixture(true);f.message({snapshot:f.snapshot});f.visible();f.step();assert.equal(f.frames.length,0)});
check('offscreen does not start an animation loop',()=>{const f=fixture();f.message({snapshot:f.snapshot});assert.equal(f.frames.length,0)});
check('closed panel stops animation',()=>{const f=fixture();f.message({snapshot:f.snapshot,open:false});f.visible();assert.equal(f.frames.length,0)});
check('detail zoom is reversible and fourfold',()=>{const f=fixture();f.ids['detail-zoom'].handlers.click();assert.match(f.svg.attrs.viewBox,/160 90$/);f.ids['detail-zoom'].handlers.click();assert.equal(f.svg.attrs.viewBox,'0 0 640 360')});
check('part controls provide a non-hover explanation and seek a relevant story',()=>{const f=fixture();f.buttons[2].handlers.click();assert.match(f.ids['part-description'].textContent,/data requests/);assert.equal(f.buttons[2].attrs['aria-pressed'],'true');assert.match(f.ids['step-title'].textContent,/waiting tray/)});
check('guide steps do not overwrite or mutate live counters',()=>{const f=fixture();f.message({snapshot:Object.freeze({...f.snapshot})});const before=f.ids['queue-count'].textContent;f.ids['guide-story'].handlers.change({target:{value:'refresh'}});f.steps[1].handlers.click();f.visible();f.step();assert.match(f.ids['example-count'].textContent,/1 waiting/);assert.equal(f.ids['queue-count'].textContent,before);assert.equal(f.snapshot.queue_count,2)});
check('scrubbing provider step moves the die and shank, not just a highlight',()=>{const f=fixture(true);f.ids['guide-story'].handlers.change({target:{value:'refresh'}});f.ids['guide-progress'].handlers.input({target:{value:'750'}});f.visible();f.step();assert.equal(JSON.parse(f.ids['live-die'].attrs.transform)[2],-28.2);assert.equal(f.ids['live-stem'].attrs.transform,f.ids['live-die'].attrs.transform);assert.match(f.ids['step-title'].textContent,/APILayer/)});
check('pause freezes mechanical motion as live metadata updates',()=>{const f=fixture();f.visible();f.step();f.ids['pause-illustration'].handlers.click();f.step();const before=f.ids['live-drawer'].attrs.transform;f.advance(5000);f.message({snapshot:f.snapshot});f.step();assert.equal(f.ids['live-drawer'].attrs.transform,before)});
check('reduced motion uses next-step controls without autoplay',()=>{const f=fixture(true);f.ids['guide-play'].handlers.click();assert.match(f.ids['step-title'].textContent,/2\./);f.visible();f.step();assert.equal(f.frames.length,0)});
check('animated example ends and settles instead of looping forever',()=>{const f=fixture();f.visible();for(let i=0;i<1100&&f.frames.length;i++){f.advance(33);f.step();}assert.equal(f.frames.length,0);assert.equal(f.ids['guide-play'].textContent,'Play again')});
