// Simplified teaching stories. These never represent a live provider request.
export const GUIDE_SECONDS = 12;
export const GUIDE_STORIES = {
  compare: { title: 'Compare currencies', intro: 'You choose USD and HUF against EUR. Exchange Universe can build the comparison from rates it already saved.',
    steps: [
      {part:'cache',title:'You choose currencies',screen:'The currency cards and comparison chart need exchange rates.',why:'Changing the selection does not itself require another current-rate request.',drawer:0,latch:0,stroke:0,queue:0,requests:0},
      {part:'cache',title:'Open the saved rates',screen:'The app reads its existing rate data.',why:'Saved data—also called a cache—can be reused by visitors handled by this server.',drawer:40,latch:0,stroke:0,queue:0,requests:0},
      {part:'cache',title:'Calculate the comparison',screen:'The app computes quotes and movement against your selected base.',why:'The calculations happen using saved observations. Choosing a base is not a currency trade.',drawer:40,latch:0,stroke:0,queue:0,requests:0},
      {part:'cache',title:'Show your cards and chart',screen:'You can compare the currencies without another current-rate request.',why:'If the chosen dates are not saved, a separate history request may still be needed.',drawer:28,latch:0,stroke:0,queue:0,requests:0}
    ] },
  refresh: {title:'Request newer rates',intro:'Imagine the saved rates are old enough and the app is allowed to check for newer data. This example does not press the real Refresh rates button.',
    steps: [
      {part:'gate',title:'Check whether a request is allowed',screen:'You ask for newer current rates.',why:'The real app checks recent fetches, recent attempts, waiting work and provider restrictions first.',drawer:0,latch:24,stroke:0,queue:0,requests:0},
      {part:'queue',title:'Put one request in the waiting tray',screen:'The existing rates remain available while new work waits.',why:'The tray represents data requests, not people or job applications. One provider task runs at a time.',drawer:0,latch:24,stroke:0,queue:1,requests:0},
      {part:'worker',title:'Ask APILayer for current rates',screen:'The app contacts its external rate source, APILayer.',why:'This is the step that uses a provider request. Press motion means work is in progress, not one API call per stroke.',drawer:0,latch:24,stroke:1,queue:0,requests:1},
      {part:'cache',title:'Save the response for reuse',screen:'Currency cards and the newest chart observation can update.',why:'Only a successful response replaces the saved rates. Provider observation time can differ from fetch time.',drawer:40,latch:0,stroke:0,queue:0,requests:1}
    ] },
  history: {title:'Load a date range',intro:'Imagine you choose dates that are missing from the saved history. The app may need daily observations before drawing the full chart.',
    steps: [
      {part:'cache',title:'Look for the dates already saved',screen:'You choose a time period for the currency chart.',why:'The app first checks whether it already has those daily observations.',drawer:40,latch:0,stroke:0,queue:0,requests:0},
      {part:'queue',title:'Queue missing daily history',screen:'The missing observations are requested in the background.',why:'Duplicate ranges are not queued again. Up to three waiting-plus-active history tasks fit the current cap.',drawer:16,latch:24,stroke:0,queue:1,requests:0},
      {part:'worker',title:'Receive daily observations',screen:'APILayer supplies the requested date-range data.',why:'Daily history is not an hourly archive. The requested range must also satisfy the app’s date limits.',drawer:16,latch:24,stroke:1,queue:0,requests:1},
      {part:'cache',title:'Store history and redraw the chart',screen:'The chart can use the newly saved daily observations.',why:'Other comparisons can reuse those dates. Missing observations remain missing; values are not invented.',drawer:40,latch:0,stroke:0,queue:0,requests:1}
    ] },
  wait: {title:'Provider asks us to wait',intro:'Imagine a request fails or the provider limits further requests. The app must wait rather than let every visitor retry immediately.',
    steps: [
      {part:'worker',title:'A data request encounters a restriction',screen:'Newer data cannot be obtained in this example.',why:'The provider may report a rate limit, quota problem or another failure. This is not a report about your account.',drawer:0,latch:24,stroke:1,queue:0,requests:1},
      {part:'gate',title:'Close the request gate',screen:'Another Refresh rates action will not bypass the wait.',why:'A cooldown means a required pause before another attempt. Some restrictions need the operator to intervene.',drawer:0,latch:0,stroke:0,queue:0,requests:1},
      {part:'cache',title:'Keep the last saved observations',screen:'The dashboard can show available older data with its date.',why:'A failed request does not turn older rates into fresh quotes. The timestamp tells you what you are viewing.',drawer:40,latch:0,stroke:0,queue:0,requests:1},
      {part:'gate',title:'Wait before trying again',screen:'New data may be checked when the relevant restriction allows it.',why:'The app’s automatic check interval also adapts to provider request quota. This example does not claim quota remains.',drawer:28,latch:0,stroke:0,queue:0,requests:1}
    ] }
};
export function guideAt(storyId, seconds) {
  const story=GUIDE_STORIES[storyId] || GUIDE_STORIES.compare;
  const time=Math.max(0,Math.min(GUIDE_SECONDS,Number(seconds)||0));
  const step=Math.min(3,Math.floor(time/3));
  return {...story.steps[step],step,time,finished:time===GUIDE_SECONDS};
}
export function guideStroke(time) {
  // One slow down-and-up cycle while this phase is active.
  const phase=(time%3)/3;
  return 28.2*Math.sin(Math.PI*phase)**2;
}
