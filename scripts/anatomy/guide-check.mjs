import assert from 'node:assert/strict';
import {GUIDE_STORIES,GUIDE_SECONDS,guideAt,guideStroke} from './guide-model.mjs';
const checks=[];
for(const id of Object.keys(GUIDE_STORIES)){
  assert.equal(GUIDE_STORIES[id].steps.length,4);
  for(let t=0;t<=GUIDE_SECONDS;t+=.125){
    const s=guideAt(id,t);assert.ok(s.step>=0&&s.step<=3);assert.ok(s.queue>=0&&s.queue<=1);
    assert.ok(s.requests>=0&&s.requests<=1);assert.ok(s.drawer>=0&&s.drawer<=40);assert.ok(s.latch>=0&&s.latch<=24);
    assert.ok(s.title&&s.screen&&s.why);assert.ok(['cache','worker','queue','gate'].includes(s.part));
  }
  checks.push(id+' story has four bounded, explained steps');
}
assert.equal(guideAt('compare',GUIDE_SECONDS).requests,0);checks.push('comparison uses saved data with no example provider request');
for(const id of ['refresh','history']){
  assert.equal(guideAt(id,3).queue,1);assert.equal(guideAt(id,6).queue,0);
  assert.equal(guideAt(id,6).requests,1);assert.equal(guideAt(id,9).part,'cache');
}checks.push('new-data stories move waiting work into one request, then saved observations');
assert.equal(guideAt('wait',3).latch,0);assert.equal(guideAt('wait',6).part,'cache');checks.push('provider restriction closes the gate and retains saved data');
assert.equal(guideAt('missing',-100).step,0);assert.equal(guideAt('compare',Infinity).step,3);checks.push('unknown stories and outside times stay bounded');
assert.equal(guideStroke(6),0);assert.equal(guideStroke(7.5),28.2);assert.ok(guideStroke(8.99)<.01);checks.push('press has a continuous full down-and-up stroke');
assert.equal(guideAt('compare',12).finished,true);checks.push('example has a finite endpoint');
for(const c of checks)console.log('PASS:',c);
