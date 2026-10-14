import {readFileSync,writeFileSync,mkdirSync} from 'node:fs';
import {dirname,join} from 'node:path';
import {fileURLToPath} from 'node:url';
import * as k from './vendor/iso-kit.mjs';
import {svg,P,solidCount} from './geometry.mjs';
import {LINE_ENDS} from './vendor/line-ends.mjs';
const here=dirname(fileURLToPath(import.meta.url));
const out=join(here,'../../www/anatomy');mkdirSync(out,{recursive:true});
const panel=`<header class="guide-intro"><p class="eyebrow">EXCHANGE UNIVERSE · UNDER THE SURFACE</p><h1>Where do the rates on your chart come from?</h1><p>You choose currencies. The app reuses saved observations or asks its rate source for missing data. This small machine explains the difference.</p></header>
<div class="mode-controls" role="group" aria-label="Choose explanation or actual app status"><button id="mode-guide" type="button" aria-pressed="true">Animated guide</button><button id="mode-live" type="button" aria-pressed="false" disabled>Live app status</button></div>
<p id="mode-note" class="mode-note">Animated example—not live API activity. No requests are sent.</p>
<section id="guide-controls" aria-label="Choose an example"><label for="guide-story">What do you do in the dashboard?</label><select id="guide-story"><option value="compare">Compare currencies</option><option value="refresh" selected>Request newer rates</option><option value="history">Load a date range</option><option value="wait">Provider asks us to wait</option></select><p id="story-intro"></p></section>
<section id="guide-playback" aria-label="Example playback"><div class="play-controls"><button id="guide-play" type="button">Pause example</button><button id="guide-replay" type="button">Replay from start</button></div><label for="guide-progress">Explore the 12-second example</label><input id="guide-progress" type="range" min="0" max="1200" value="0" step="25" aria-valuetext="Step 1 of 4"><p id="motion-note" class="footnote"></p></section>
<div class="machine" id="machine">${svg}<span class="corner top-left">Fig 1</span><span class="corner top-right">From observations to your chart</span><span class="corner bottom-left">Tap a part to explore</span><span class="corner bottom-right" id="machine-readout">Saved data example</span></div>
<section id="guide-narrative" aria-label="What this example means"><div class="story-progress" id="story-steps" role="group" aria-label="Example steps">${Array.from({length:4},(_,i)=>`<button type="button" data-step="${i}" aria-pressed="${i===0}"><span>${i+1}</span><span data-step-title="${i}">Step ${i+1}</span></button>`).join('')}</div><h2 id="step-title"></h2><p id="step-screen"></p><p id="step-why" class="explanation"></p><p id="example-count" class="example-count"></p><span id="phase-announcement" class="sr-only" aria-live="polite"></span></section>
<div class="parts" aria-label="Inspect the rate-serving system">
<button type="button" data-select="cache" aria-pressed="true" aria-controls="part-description">Saved exchange rates</button>
<button type="button" data-select="worker" aria-pressed="false" aria-controls="part-description">External rate source</button>
<button type="button" data-select="queue" aria-pressed="false" aria-controls="part-description">Requests waiting</button>
<button type="button" data-select="gate" aria-pressed="false" aria-controls="part-description">Request protection</button></div>
<div class="view-controls"><button type="button" id="detail-zoom" aria-pressed="false" aria-controls="machine">Zoom selected part</button><button type="button" id="pause-illustration" aria-pressed="false" aria-controls="machine">Pause illustration</button></div>
<p id="part-description"></p><details class="glossary"><summary>What the technical words mean</summary><dl><div><dt>Saved rates / cache</dt><dd>Observations stored so the app can reuse them instead of asking again.</dd></div><div><dt>Rate source / provider</dt><dd>APILayer, the external service supplying exchange-rate observations.</dd></div><div><dt>Request / job</dt><dd>One task to obtain current rates, currency names or a range of daily history—not a visitor or a currency trade.</dd></div><div><dt>Waiting requests / queue</dt><dd>Data tasks waiting behind the one currently running.</dd></div><div><dt>Cooldown</dt><dd>A required pause before the app may try another request.</dd></div><div><dt>Fetch time vs observation time</dt><dd>When the app received data can differ from when the provider observed the rates.</dd></div></dl></details>
<section id="live-panel" hidden aria-label="Actual server status"><div class="live-heading"><p id="connection" role="status">Waiting for this server…</p><p id="sample-time">No snapshot received.</p></div><dl class="metrics"><div><dt>Saved data received</dt><dd id="cache-age">Unknown</dd></div><div><dt>Data being requested now</dt><dd id="active-job">Unknown</dd></div><div><dt>Requests waiting</dt><dd id="queue-count">Unknown</dd></div><div><dt>Daily-history requests</dt><dd id="history-count">Unknown</dd></div><div><dt>Can Refresh rates request new data?</dt><dd id="refresh-state">Unknown</dd></div><div><dt>Automatic check interval</dt><dd id="auto-interval">Unknown</dd></div></dl><p class="footnote" id="observation">No provider observation timestamp received.</p></section>
<p class="footnote">This is a physical metaphor, not real equipment. The guide is a simplified example. Live status describes only this Shiny server process. This panel never fetches rates or modifies its queue.</p>`;
// Geometry is already SVG. The browser needs only the kit's projected axis
// vectors for translation, not its complete geometry/card-building runtime.
const axes=[[1,0,0],[0,1,0],[0,0,1]].map(axis=>k.axisVector(P,axis));
const motionRuntime=`const LIVE_PROJECTION=${JSON.stringify(P)};const MOTION_AXES=${JSON.stringify(axes)};
function translateAlong(_projection,v){return 'translate('+MOTION_AXES.reduce((sum,axis,i)=>sum+axis[0]*v[i],0).toFixed(3)+' '+MOTION_AXES.reduce((sum,axis,i)=>sum+axis[1]*v[i],0).toFixed(3)+')';}\n`;
let live=readFileSync(join(here,'guide-model.mjs'),'utf8').replace(/^export /gm,'')+'\n'+readFileSync(join(here,'interactive.js'),'utf8');
if(process.argv.includes('--verify'))live+=`\nconst reviewLines=${LINE_ENDS};\nsetTimeout(()=>console.log('ANATOMY_LINES '+JSON.stringify(reviewLines({select:'.machine'}))),1500);\ndocument.querySelectorAll('[data-select],#detail-zoom').forEach(b=>b.addEventListener('click',()=>setTimeout(()=>console.log('ANATOMY_LINES '+JSON.stringify(reviewLines({select:'.machine'}))),500)));`;
const css=readFileSync(join(here,'panel.css'),'utf8');
const license=readFileSync(join(here,'vendor/ANATOMY-LICENSE.txt'),'utf8');
let html=k.pageHtml({title:'How Exchange Universe serves rates',theme:'light',body:panel,script:motionRuntime+live,width:760});
html=html.replace('</head>',`<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline'; img-src data:; connect-src 'none'; base-uri 'none'; form-action 'none'"><style>${css}</style></head>`);
html=html.replace('<body ',`<!-- Anatomy geometry, MIT license:\n${license}\n-->\n<body `);
writeFileSync(join(out,'cache-status.html'),html);
writeFileSync(join(out,'ANATOMY-LICENSE.txt'),license);
console.log('Built live read-only panel:',solidCount,'solids;',Buffer.byteLength(html),'bytes');
