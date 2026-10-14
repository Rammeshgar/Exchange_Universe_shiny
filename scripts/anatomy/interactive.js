const liveById=id=>document.getElementById(id);
const presentation=new URLSearchParams(location.search).get('view');
if(presentation==='guide'||presentation==='live')document.body.dataset.presentation=presentation;
const descriptions={
  cache:'The cabinet is the app’s saved exchange-rate data. Like keeping a receipt, saving observations lets Exchange Universe rebuild cards, conversions and charts without fetching the same data again. Six sheets are illustrative—not six currencies.',
  worker:'The press stands for asking APILayer, the external rate source, for data. It moves down and back while that example step is active. The real app runs one provider task at a time; press strokes are not a count of API calls.',
  queue:'The inbox holds data requests that are waiting—for example, a missing date range for the chart. It is not a line of visitors. Live status shows one card per waiting task, with the active task counted separately.',
  gate:'The latch protects your request allowance. It permits new work only when recent attempts, existing requests, capacity and provider restrictions allow it. A closed latch does not mean the dashboard must be blank: saved observations can still be shown.'
};
const jobLabels={idle:'Nothing—saved data can be reused',latest:'Current exchange rates',symbols:'Currency names',history:'Daily observations'};
const gateLabels={ready:'Yes, at this snapshot',recent_cache:'Not yet—rates were received recently',recent_attempt:'Not yet—a request was attempted recently',cooldown:'Not yet—a waiting period applies',operator_cooldown:'No—operator action is needed',latest_pending:'No—already waiting or in progress',queue_full:'Not yet—the waiting tray is full',invalid_cache:'Unknown—saved-data timestamp is invalid'};
const finite=n=>typeof n==='number'&&Number.isFinite(n)&&n>=0;
const duration=n=>!finite(n)?'Unknown':n<60?Math.floor(n)+' seconds':n<3600?Math.floor(n/60)+' minutes':n<86400?(n/3600).toFixed(1)+' hours':(n/86400).toFixed(1)+' days';
const utc=n=>finite(n)&&n<8640000000000?new Date(n*1000).toLocaleString('en-GB',{timeZone:'UTC',hour12:false})+' UTC':'Unknown';
const stillness=matchMedia('(prefers-reduced-motion: reduce)');
const machine=liveById('machine'),picture=machine.querySelector('svg');
const drawer=liveById('live-drawer'),latch=liveById('live-latch'),die=liveById('live-die'),stem=liveById('live-stem');
const cards=[...document.querySelectorAll('[data-queue-card]')];
const partNodes=[...document.querySelectorAll('[data-machine-part]')];
const partButtons=[...document.querySelectorAll('[data-select]')],stepButtons=[...document.querySelectorAll('[data-step]')];
// Measure once rather than read layout during motion. Cache zoom includes travel.
const boxes=Object.fromEntries(partNodes.map(g=>[g.dataset.machinePart,g.getBBox()]));
let snapshot=null,received=0,transport=false,panelOpen=true,visible=false,selected='cache';
let mode='guide',story='refresh',guideTime=0,playing=!stillness.matches,paused=false,zoomed=false;
let raf=0,lastFrame=0,clock=0,drawerAt=0,latchAt=0,strokeAt=0,lastPhase='',announceEnabled=false;
const setText=(id,text)=>{if(liveById(id).textContent!==text)liveById(id).textContent=text;};
function fresh(){return transport&&snapshot&&performance.now()-received<15000&&Math.abs(Date.now()/1000-snapshot.sampled_at)<30;}
function selectPart(part){
  if(!Object.hasOwn(descriptions,part))return;
  selected=part;
  partButtons.forEach(b=>b.setAttribute('aria-pressed',String(b.dataset.select===part)));
  partNodes.forEach(g=>g.toggleAttribute('data-highlight',g.dataset.machinePart===part));
  setText('part-description',descriptions[part]);if(zoomed)zoomPart();
}
function zoomPart(){
  if(!zoomed){picture.setAttribute('viewBox','0 0 640 360');return;}
  const b=boxes[selected],extra=selected==='cache'?20:0;
  picture.setAttribute('viewBox',[b.x+b.width/2-80,b.y+b.height/2+extra-45,160,90].join(' '));
}
function showGuide(force=false){
  const state=guideAt(story,guideTime),key=story+':'+state.step;
  if(force||lastPhase!==key){
    lastPhase=key;selectPart(state.part);setText('story-intro',GUIDE_STORIES[story].intro);
    stepButtons.forEach(b=>{b.setAttribute('aria-pressed',String(Number(b.dataset.step)===state.step));b.querySelector('[data-step-title]').textContent=GUIDE_STORIES[story].steps[Number(b.dataset.step)].title;});
    setText('step-title',(state.step+1)+'. '+state.title);setText('step-screen',state.screen);setText('step-why',state.why);
    setText('example-count','Example only · '+state.requests+' provider request'+(state.requests===1?'':'s')+' · '+state.queue+' waiting');
    if(announceEnabled)setText('phase-announcement','Example step '+(state.step+1)+' of 4. '+state.title);
    liveById('guide-progress').setAttribute('aria-valuetext','Step '+(state.step+1)+' of 4: '+state.title);
  }
  liveById('guide-progress').value=String(Math.round(guideTime*100));
  setText('guide-play',stillness.matches?'Next step':playing?'Pause example':guideTime>=GUIDE_SECONDS?'Play again':'Play example');
  setText('motion-note',stillness.matches?'Reduced motion is on. Use Next step or the four step buttons; nothing needs to animate to understand the example.':'Play, pause or drag the progress control. This does not press any real dashboard action.');
  setText('machine-readout','Example · step '+(state.step+1)+' / 4');
}
function statusText(){
  const known=!!fresh();liveById('mode-live').disabled=!snapshot;
  if(mode==='guide')setText('mode-note','Animated example—not live API activity. No requests are sent.'+(snapshot||presentation==='guide'?'':' Live status is available inside the connected Shiny app.'));
  setText('connection',!snapshot?'No live app is connected.':!transport?'Disconnected—these values are last known':!known?'Snapshot is old—current status is unknown':'Actual server snapshot · updates every 5 seconds');
  setText('sample-time',snapshot?'Sampled '+utc(snapshot.sampled_at):'The guide works without a Shiny server.');
  const prefix=known?'':'Last known: ';
  setText('cache-age',snapshot?prefix+(snapshot.cache_present?duration(snapshot.cache_age_seconds)+' ago':'No saved observations'):'Unknown');
  setText('active-job',snapshot?prefix+jobLabels[snapshot.active_type]:'Unknown');
  setText('queue-count',snapshot?prefix+snapshot.queue_count+' / '+snapshot.queue_cap:'Unknown');
  setText('history-count',snapshot?prefix+snapshot.history_jobs+' / '+snapshot.history_cap:'Unknown');
  setText('refresh-state',snapshot?prefix+gateLabels[snapshot.refresh_reason]+(snapshot.refresh_reason==='cooldown'?' · '+duration(snapshot.cooldown_seconds)+' at sample':''):'Unknown');
  setText('auto-interval',snapshot?prefix+duration(snapshot.automatic_interval_seconds):'Unknown');
  setText('observation',snapshot?'The provider observed these rates at '+utc(snapshot.observation_at)+(snapshot.cache_warning?' · The last rate check failed; available saved data was retained.':''):'No provider observation timestamp received.');
  if(mode==='live'){
    machine.dataset.fresh=String(known);
    setText('machine-readout',known?(snapshot.active_type==='idle'?'Saved data / no request':jobLabels[snapshot.active_type]+' in progress'):'Live status unknown');
  }
  run();
}
function setMode(next){
  if(next==='live'&&!snapshot&&presentation!=='live')return;
  mode=next;machine.dataset.mode=mode;
  liveById('mode-guide').setAttribute('aria-pressed',String(mode==='guide'));liveById('mode-live').setAttribute('aria-pressed',String(mode==='live'));
  for(const id of ['guide-controls','guide-playback','guide-narrative'])liveById(id).toggleAttribute('hidden',mode!=='guide');
  liveById('live-panel').toggleAttribute('hidden',mode!=='live');machine.dataset.fresh=mode==='guide'?'true':String(!!fresh());
  setText('mode-note',mode==='guide'?'Animated example—not live API activity. No requests are sent.':'Actual app status—not the teaching example. An idle app stays idle. Opening the cabinet only illustrates inspecting saved data.');
  if(mode==='guide')showGuide(true);else statusText();run();
}
function renderParts(state){
  liveById('cache-sheets').toggleAttribute('hidden',!state.saved);
  cards.forEach(g=>g.toggleAttribute('hidden',Number(g.dataset.queueCard)>=state.queue));
  liveById('example-paper').toggleAttribute('hidden',mode!=='guide'||!state.working);machine.dataset.example=mode==='guide'?story:'';
}
function tick(now){
  raf=0;if(!visible||!panelOpen||document.hidden){lastFrame=0;return;}
  const dt=lastFrame?Math.min((now-lastFrame)/1000,1/30):1/60;lastFrame=now;
  const calm=stillness.matches,active=mode==='live'&&fresh()&&snapshot.active_type!=='idle';
  if(!paused&&!calm){clock+=dt;if(mode==='guide'&&playing){guideTime=Math.min(GUIDE_SECONDS,guideTime+dt);if(guideTime>=GUIDE_SECONDS)playing=false;}}
  const g=guideAt(story,guideTime);
  const state=mode==='guide'?{saved:true,queue:g.queue,drawer:g.drawer,latch:g.latch,working:!!g.stroke,stroke:g.stroke?guideStroke(guideTime):0}:
    {saved:!!snapshot?.cache_present,queue:snapshot?.queue_count||0,drawer:snapshot?.cache_present?(selected==='cache'?40:24):0,latch:fresh()&&snapshot.refresh_reason==='ready'?24:0,working:active,stroke:active?guideStroke(clock):0};
  if(mode==='guide')showGuide();renderParts(state);
  const follow=(at,target)=>calm?target:Math.abs(target-at)<.02?target:at+(target-at)*(1-Math.exp(-dt/.18));
  if(!paused||calm){drawerAt=follow(drawerAt,state.drawer);latchAt=follow(latchAt,state.latch);strokeAt=follow(strokeAt,state.stroke);}
  drawer.setAttribute('transform',translateAlong(LIVE_PROJECTION,[0,drawerAt,0]));latch.setAttribute('transform',translateAlong(LIVE_PROJECTION,[latchAt,0,0]));
  const pressTransform=translateAlong(LIVE_PROJECTION,[0,0,-strokeAt]);die.setAttribute('transform',pressTransform);stem.setAttribute('transform',pressTransform);
  machine.dataset.frameCount=String(Number(machine.dataset.frameCount||0)+1);
  machine.dataset.motion=JSON.stringify({drawer:+drawerAt.toFixed(2),latch:+latchAt.toFixed(2),press:+strokeAt.toFixed(2)});
  const moving=Math.abs(drawerAt-state.drawer)>.02||Math.abs(latchAt-state.latch)>.02||Math.abs(strokeAt-state.stroke)>.02;
  if(!paused&&!calm&&(moving||mode==='guide'&&playing||active))raf=requestAnimationFrame(tick);
}
function run(){if(!raf&&visible&&panelOpen&&!document.hidden){lastFrame=0;raf=requestAnimationFrame(tick);}}
function revealMachine(){if(presentation!=='guide')machine.scrollIntoView({block:'center',behavior:stillness.matches?'auto':'smooth'});}
function seek(seconds){playing=false;guideTime=Math.max(0,Math.min(GUIDE_SECONDS,seconds));showGuide(true);run();}
function inspect(part){
  announceEnabled=true;
  if(mode==='guide'){
    let index=GUIDE_STORIES[story].steps.findIndex(s=>s.part===part);
    if(index<0){story='refresh';liveById('guide-story').value=story;index=GUIDE_STORIES[story].steps.findIndex(s=>s.part===part);}
    seek(index*3+(part==='worker'?1.5:0));
  }else selectPart(part);
  run();revealMachine();
}
function acceptSnapshot(s){
  if(!s||s.version!==1||!finite(s.sampled_at)||typeof s.cache_present!=='boolean'||typeof s.cache_warning!=='boolean')return false;
  if(!Object.hasOwn(jobLabels,s.active_type)||!Object.hasOwn(gateLabels,s.refresh_reason))return false;
  if(s.queue_cap!==8||s.history_cap!==3||!Number.isInteger(s.queue_count)||s.queue_count<0||s.queue_count>8||!Number.isInteger(s.history_jobs)||s.history_jobs<0||s.history_jobs>3)return false;
  for(const key of ['cache_age_seconds','attempt_age_seconds','observation_at','cooldown_seconds','automatic_interval_seconds'])if(s[key]!==null&&!finite(s[key]))return false;
  return true;
}
window.addEventListener('message',event=>{
  if(event.source!==parent||event.origin!==location.origin||event.data?.type!=='exchange-anatomy')return;
  const m=event.data;panelOpen=m.open!==false;
  if(m.theme==='light'||m.theme==='dark')document.body.dataset.theme=m.theme;
  if(m.disconnected===true)transport=false;else if(acceptSnapshot(m.snapshot)){snapshot=m.snapshot;received=performance.now();transport=true;}
  if(presentation==='live'&&snapshot&&mode!=='live')setMode('live');
  statusText();
});
partButtons.forEach(b=>b.addEventListener('click',()=>inspect(b.dataset.select)));
partNodes.forEach(g=>{g.style.cursor='pointer';g.addEventListener('click',()=>inspect(g.dataset.machinePart));});
stepButtons.forEach(b=>b.addEventListener('click',()=>{seek(Number(b.dataset.step)*3);revealMachine();}));
liveById('guide-story').addEventListener('change',e=>{story=Object.hasOwn(GUIDE_STORIES,e.target.value)?e.target.value:'compare';guideTime=0;playing=!stillness.matches;paused=false;setText('pause-illustration','Pause illustration');liveById('pause-illustration').setAttribute('aria-pressed','false');showGuide(true);run();});
liveById('guide-progress').addEventListener('input',e=>seek(Number(e.target.value)/100));
liveById('guide-progress').addEventListener('focus',()=>{playing=false;showGuide();});
liveById('guide-play').addEventListener('click',()=>{
  paused=false;setText('pause-illustration','Pause illustration');liveById('pause-illustration').setAttribute('aria-pressed','false');
  if(stillness.matches)seek(((guideAt(story,guideTime).step+1)%4)*3);
  else{if(guideTime>=GUIDE_SECONDS)guideTime=0;playing=!playing;showGuide(true);run();}
  revealMachine();
});
liveById('guide-replay').addEventListener('click',()=>{guideTime=0;playing=!stillness.matches;paused=false;liveById('pause-illustration').setAttribute('aria-pressed','false');setText('pause-illustration','Pause illustration');showGuide(true);run();revealMachine();});
liveById('mode-guide').addEventListener('click',()=>setMode('guide'));liveById('mode-live').addEventListener('click',()=>setMode('live'));
liveById('detail-zoom').addEventListener('click',()=>{zoomed=!zoomed;liveById('detail-zoom').setAttribute('aria-pressed',String(zoomed));setText('detail-zoom',zoomed?'Show whole machine':'Zoom selected part');zoomPart();run();revealMachine();});
liveById('pause-illustration').addEventListener('click',()=>{paused=!paused;liveById('pause-illustration').setAttribute('aria-pressed',String(paused));setText('pause-illustration',paused?'Resume illustration':'Pause illustration');run();});
document.addEventListener('keydown',e=>{
  if(e.key!=='Escape')return;e.preventDefault();
  if(zoomed){zoomed=false;liveById('detail-zoom').setAttribute('aria-pressed','false');setText('detail-zoom','Zoom selected part');zoomPart();run();}
  else if(parent!==window)parent.postMessage({type:'exchange-anatomy-close'},location.origin);
});
new IntersectionObserver(entries=>{visible=entries.at(-1).isIntersecting;run();},{rootMargin:'0px'}).observe(machine);
stillness.addEventListener('change',()=>{if(stillness.matches)playing=false;showGuide(true);run();});document.addEventListener('visibilitychange',run);
document.addEventListener('focusin',()=>{announceEnabled=true;if(mode==='guide'){const s=guideAt(story,guideTime);setText('phase-announcement','Example step '+(s.step+1)+' of 4. '+s.title);}});
setInterval(()=>{if(snapshot)statusText();},1000);
let lastHeight=0;
new ResizeObserver(()=>{const height=Math.ceil(document.querySelector('main').getBoundingClientRect().height)+8;if(height!==lastHeight){lastHeight=height;parent.postMessage({type:'exchange-anatomy-height',height},location.origin);}}).observe(document.querySelector('main'));
setMode(presentation==='live'?'live':'guide');statusText();parent.postMessage({type:'exchange-anatomy-ready'},location.origin);
