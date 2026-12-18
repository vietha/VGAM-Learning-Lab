document.addEventListener('click', async function(event) {
  const chapter = event.target.closest('[data-chapter]');
  if (chapter?.dataset.studyCase) {
    const target = 'study-' + chapter.dataset.studyCase;
    const observer = new MutationObserver(() => {
      const study = document.getElementById(target);
      if (!study) return;
      observer.disconnect();
      study.open = true;
      requestAnimationFrame(() => {
        study.querySelector('summary').focus({preventScroll:true});
        study.scrollIntoView({block:'start',behavior:'instant'});
      });
    });
    observer.observe(document.getElementById('page'), {childList:true, subtree:true});
    setTimeout(() => observer.disconnect(), 15000);
  }
  if (chapter && window.Shiny) Shiny.setInputValue('chapter', Number(chapter.dataset.chapter), {priority:'event'});
  const copy = event.target.closest('.copy-code');
  if (copy) {
    const text = copy.closest('.code-block').querySelector('code').textContent;
    try { await navigator.clipboard.writeText(text); copy.textContent = 'Copied!'; }
    catch (_) { copy.textContent = 'Select code to copy'; }
    setTimeout(() => { copy.textContent = 'Copy code'; }, 2000);
  }
});
$(document).on('shiny:connected',function(){
  Shiny.addCustomMessageHandler('scrollTop',function(message){window.scrollTo({top:0,behavior:window.matchMedia('(prefers-reduced-motion: reduce)').matches?'instant':'smooth'});});
});
// Reading preferences stay in this browser; no server round trip is needed.
function applyReadingPreferences() {
  let size = '19', tone = 'white';
  try { size = localStorage.getItem('vgam-reading-size') || size; tone = localStorage.getItem('vgam-reading-tone') || tone; } catch (_) {}
  if (!['19','21','23'].includes(size)) size = '19';
  if (!['white','cream'].includes(tone)) tone = 'white';
  document.documentElement.style.setProperty('--reading-size', size + 'px');
  document.documentElement.dataset.readingTone = tone;
  const sizeInput = document.getElementById('reading_size'), toneInput = document.getElementById('reading_tone');
  if (sizeInput) sizeInput.value = size;
  if (toneInput) toneInput.value = tone;
}
document.addEventListener('change', function(event) {
  if (!['reading_size','reading_tone'].includes(event.target.id)) return;
  const isSize = event.target.id === 'reading_size';
  const value = event.target.value;
  try { localStorage.setItem(isSize ? 'vgam-reading-size' : 'vgam-reading-tone', value); } catch (_) {}
  if (isSize) document.documentElement.style.setProperty('--reading-size', value + 'px');
  else document.documentElement.dataset.readingTone = value;
});
if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', applyReadingPreferences);
else applyReadingPreferences();
// Typeset only newly inserted teaching content. Ignore code examples and plots.
function renderLessonMath(root) {
  if (!window.katex) return;
  root.querySelectorAll('.math-tex:not([data-typeset])').forEach(node => {
    node.dataset.typeset = 'true';
    katex.render(node.dataset.tex, node, {displayMode:node.dataset.display === 'true',throwOnError:false,strict:'warn',trust:false,output:'htmlAndMathml'});
  });
  if (window.renderMathInElement) root.querySelectorAll('.math-prose:not([data-typeset])').forEach(node => {
    node.dataset.typeset = 'true';
    renderMathInElement(node,{delimiters:[{left:'$$',right:'$$',display:true},{left:'$',right:'$',display:false}],throwOnError:false,trust:false});
  });
}
function observeLessonMath() {
  const page = document.getElementById('page');
  if (!page) return;
  renderLessonMath(page);
  let scheduled = false;
  new MutationObserver(() => {
    if (scheduled) return;
    scheduled = true;
    requestAnimationFrame(() => { scheduled = false; renderLessonMath(page); });
  }).observe(page,{childList:true,subtree:true});
}
if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', observeLessonMath);
else observeLessonMath();
// Reading-navigation links select a tab before moving to its content.
document.addEventListener('click',function(event){
  const link=event.target.closest('[data-study-tab]');if(!link)return;
  const root=document.querySelector('.study-tabs');if(!root)return;
  event.preventDefault();
  const tab=findStudyTab(link.dataset.studyTab);
  if (link.dataset.openCode) {
    const code = root.querySelector('.tab-pane[data-value="practice"] details.application-code');
    if (code) code.open = true;
  }
  if(tab){tab.click();tab.scrollIntoView({block:'nearest',inline:'nearest'});root.scrollIntoView({behavior:matchMedia('(prefers-reduced-motion: reduce)').matches?'instant':'smooth',block:'start'});}
});

// Stable chapter links and progress stay in this browser; no learner account is required.
const courseInitialHash = new URLSearchParams(location.hash.slice(1));
let courseInitialChapter = courseInitialHash.get('chapter');
if (!courseInitialChapter && !location.hash) {
  try { courseInitialChapter = localStorage.getItem('vgam-last-chapter'); } catch (_) {}
}
let pendingCourseTab = courseInitialHash.get('tab');
let currentCourseChapter = courseInitialChapter;
let initialCourseLocationReceived = false;
function findStudyTab(value) {
  const tabs = [...document.querySelectorAll('.study-tabs .nav a[data-value]')];
  const exact = tabs.find(t => t.dataset.value === value);
  if (exact) return exact;
  // Preserve saved links from the earlier split example/exploration layout.
  if (value === 'examples') return tabs.find(t => ['application', 'explore'].includes(t.dataset.value)) || tabs.find(t => t.dataset.value === 'practice');
  if (value === 'explore') return tabs.find(t => t.dataset.value === 'application');
  if (value === 'application') return tabs.find(t => t.dataset.value === 'explore') || tabs.find(t => t.dataset.value === 'examples');
  return null;
}
function selectPendingCourseTab() {
  if (!pendingCourseTab) return;
  const tab = findStudyTab(pendingCourseTab);
  if (tab) { pendingCourseTab = null; tab.click(); }
}
$(document).on('shiny:connected', function() {
  Shiny.addCustomMessageHandler('courseLocation', function(message) {
    if (!initialCourseLocationReceived) {
      initialCourseLocationReceived = true;
      if (courseInitialChapter && message.id !== courseInitialChapter) return;
    }
    const changed = currentCourseChapter !== message.id;
    currentCourseChapter = message.id;
    try { localStorage.setItem('vgam-last-chapter', message.id); } catch (_) {}
    const hash = new URLSearchParams(location.hash.slice(1));
    hash.set('chapter', message.id);
    if (changed && !pendingCourseTab) hash.delete('tab');
    history.replaceState(null, '', '#' + hash.toString());
    requestAnimationFrame(selectPendingCourseTab);
  });
  if (courseInitialChapter) Shiny.setInputValue('restore_chapter', courseInitialChapter, {priority:'event'});
  connectExercises();
  const page = document.getElementById('page');
  if (page) new MutationObserver(selectPendingCourseTab).observe(page, {childList:true,subtree:true});
});
$(document).on('shown.bs.tab', '.study-tabs a[data-value]', function(event) {
  const hash = new URLSearchParams(location.hash.slice(1));
  if (currentCourseChapter) hash.set('chapter', currentCourseChapter);
  if (event.target.dataset.value === 'practice' && currentCourseChapter)
    Shiny.setInputValue('exercise_action',{action:'visit',key:currentCourseChapter},{priority:'event'});
  hash.set('tab', event.target.dataset.value);
  history.replaceState(null, '', '#' + hash.toString());
});
window.addEventListener('hashchange', function() {
  const hash = new URLSearchParams(location.hash.slice(1));
  pendingCourseTab = hash.get('tab');
  if (window.Shiny && hash.get('chapter')) Shiny.setInputValue('restore_chapter',hash.get('chapter'),{priority:'event'});
  requestAnimationFrame(selectPendingCourseTab);
});

// Mark one occurrence per reading area, preserving the author's wording.
function observeTerminology() {
  const page = document.getElementById('page');
  if (!page || !window.VGAM_TERMS) return;
  const terms = window.VGAM_TERMS;
  const names = new Map();
  for (const [key, term] of Object.entries(terms)) {
    names.set(term.full.toLowerCase(),key);
    if (term.acronym) names.set(key,key);
  }
  const alternatives = [...names.keys()].sort((a,b)=>b.length-a.length)
    .map(word=>word.replace(/[.*+?^$()|[\]\\]/g,'\\$&'));
  const pattern = new RegExp('\\b('+alternatives.join('|')+')(?:s)?\\b(?!\\(|::)', 'gi');
  const tip = document.createElement('div');
  tip.id='term-tip';
  tip.setAttribute('role','tooltip');
  tip.hidden=true;
  document.body.append(tip);
  let active, pinned=false, timer;
  function close() {
    clearTimeout(timer);
    if(active) active.removeAttribute('aria-describedby');
    active=null;
    pinned=false;
    tip.hidden=true;
  }
  function place() {
    if(!active) return;
    if(!active.getClientRects().length) return close();
    const box=active.getBoundingClientRect();
    const left=Math.max(12,Math.min(box.left,document.documentElement.clientWidth-tip.offsetWidth-12));
    tip.style.left=left+'px';
    tip.style.top=(box.bottom+tip.offsetHeight+12<innerHeight ? box.bottom+6 :
      Math.max(8,box.top-tip.offsetHeight-6))+'px';
  }
  function show(button, pin=false) {
    clearTimeout(timer);
    if(pinned && !pin) return;
    if(active!==button) close();
    active=button;
    pinned=pin;
    const key=button.dataset.term;
    const term=terms[key];
    const title=document.createElement('strong');
    title.textContent=term.full+(term.acronym?' ('+key+')':'');
    tip.replaceChildren(title,term.definition);
    tip.hidden=false;
    button.setAttribute('aria-describedby',tip.id);
    place();
  }
  function deferClose() {
    if(!pinned) timer=setTimeout(close,180);
  }
  tip.addEventListener('pointerenter',()=>clearTimeout(timer));
  tip.addEventListener('pointerleave',deferClose);
  document.addEventListener('click', event=>{
    const button=event.target.closest('.defined-term');
    if(button && !(active===button && pinned)) show(button,true);
    else if(!tip.contains(event.target)) close();
  });
  document.addEventListener('keydown',e=>{if(e.key==='Escape') close()});
  window.addEventListener('resize',place);
  document.addEventListener('scroll',e=>{if(e.target!==tip)close()},true);

  const processed=new WeakSet();
  function annotate() {
    if(active && !active.getClientRects().length) close();
    const cover=page.querySelector('.course-cover');
    if(!cover && !page.querySelector('.chapter-introduction')) return;
    const seen=new Map();
    const areas = cover ? cover.querySelectorAll('.cover-acronym') :
      page.querySelectorAll('.chapter-introduction, .objectives, #theory, .tab-pane');
    for(const el of areas) {
      const area=el.closest('.tab-pane') || page;
      if(!seen.has(area)) seen.set(area,new Set([...area.querySelectorAll('.defined-term')].map(b=>b.dataset.term)));
      const used=seen.get(area);
      const walker=document.createTreeWalker(el,NodeFilter.SHOW_TEXT);
      const nodes=[];
      while(walker.nextNode()){
        const node=walker.currentNode;
        if(processed.has(node)) continue;
        const p=node.parentElement;
        if(p.closest('.math-prose:not([data-typeset])')) continue;
        processed.add(node);
        if(p.closest('button,a,pre,code,script,style,svg,select,textarea,label,summary,h1,h2,h3,h4,.katex,.math-tex,.shiny-bound-output:not(#page),table')) continue;
        nodes.push(node);
      }
      for(const node of nodes){
        const text=node.data;
        const fragment=document.createDocumentFragment();
        let start=0;
        for(const match of text.matchAll(pattern)){
          const key=names.get(match[1]) || names.get(match[1].toLowerCase());
          if(!key || used.has(key)) continue;
          used.add(key);
          const button=document.createElement('button');
          button.type='button';
          button.className='defined-term';
          button.dataset.term=key;
          button.textContent=match[0];
          button.setAttribute('aria-label','Definition of '+match[0]);
          button.addEventListener('pointerenter',e=>{if(e.pointerType==='mouse') show(button)});
          button.addEventListener('pointerleave',deferClose);
          button.addEventListener('focus',()=>{if(button.matches(':focus-visible')) show(button)});
          button.addEventListener('blur',()=>{if(active===button)close()});
          fragment.append(text.slice(start,match.index),button);
          start=match.index+match[0].length;
        }
        if(start){fragment.append(text.slice(start));node.replaceWith(fragment)}
      }
    }
  }
  let pending=false;
  new MutationObserver(()=>{
    if(!pending) requestAnimationFrame(()=>{pending=false;annotate()});
    pending=true;
  }).observe(page,{childList:true,subtree:true});
  annotate();
}
if(document.readyState==='loading') document.addEventListener('DOMContentLoaded',observeTerminology);
else observeTerminology();

document.addEventListener('click', event => {
  const trigger = event.target.closest('[data-dialog]');
  if (trigger) document.getElementById(trigger.dataset.dialog).showModal();
  if (event.target.closest('[data-close-dialog]')) event.target.closest('dialog').close();
  if (event.target.id === 'reset_reading') {
    for (const id of ['reading_size', 'reading_tone']) {
      const select = document.getElementById(id);
      select.selectedIndex = 0;
      select.dispatchEvent(new Event('change', {bubbles:true}));
    }
  }
});

// Keep the chapter and its fitted models mounted while the reader consults a lesson.
function openMathLesson(topic) {
  const dialog=document.getElementById('math-library');
  if(!dialog.open)dialog.showModal();
  dialog.querySelector('[data-close-dialog]').focus({preventScroll:true});
  Shiny.setInputValue('math_topic', Number(topic), {priority:'event'});
  window.dispatchEvent(new Event('resize'));
}
document.addEventListener('click', event=>{
  const link=event.target.closest('[data-math]');
  if(link) openMathLesson(link.dataset.math);
});
document.addEventListener('DOMContentLoaded',()=>{
  const content=document.getElementById('math_content');
  new MutationObserver(()=>{
    renderLessonMath(content);
    content.closest('.math-reader').scrollTop=0;
  }).observe(content,{childList:true});
});

// Keep the chapter and tab in the URL when moving within a lesson.
document.addEventListener('click', event => {
  const jump = event.target.closest('[data-lesson-target]');
  if (!jump) return;
  const heading = document.getElementById(jump.dataset.lessonTarget);
  if (!heading) return;
  const reveal = () => {
    heading.focus({preventScroll:true});
    heading.scrollIntoView({block:'start',behavior:'instant'});
  };
  const theory = findStudyTab('theory');
  if (theory && heading.closest('.tab-pane:not(.active)')) {
    $(theory).one('shown.bs.tab', reveal);
    theory.click();
  } else reveal();
});

// Rank local lesson matches without sending each keystroke to Shiny.
document.addEventListener('DOMContentLoaded', () => {
  const field = document.querySelector('#course-query');
  const list = document.querySelector('#course-results');
  const menu = document.querySelector('.header-menu');
  const normalize = text => text.toLowerCase().replace(/[^a-z0-9]+/g,' ').trim();
  const entries = JSON.parse(list.dataset.index).map(item => ({
    ...item, fields: [item.title,item.keywords,item.context].map(normalize)
  }));
  list.removeAttribute('data-index');
  let active = -1;
  function close() {
    list.hidden = true;
    field.setAttribute('aria-expanded','false');
    field.removeAttribute('aria-activedescendant');
    active = -1;
  }
  function highlight(i) {
    const options = list.querySelectorAll('[role=option]');
    if (!options.length) return;
    active = (i + options.length) % options.length;
    options.forEach((opt,n) => opt.setAttribute('aria-selected',n === active));
    field.setAttribute('aria-activedescendant',options[active].id);
    options[active].scrollIntoView({block:'nearest'});
  }
  function suggest() {
    close();
    const query = normalize(field.value);
    if (!query) return;
    menu.open = false;
    const terms = query.split(' ');
    const matches = entries.map(item => {
      if (item.chapter && item.fields[1].split(' ')[0] === query) return {item,score:100};
      const number = item.math ? 'm'+item.math : String(item.chapter);
      if (query === number || query === 'chapter '+number) return {item,score:1000};
      const scores = terms.map(term => Math.max(...item.fields.map((text,i) => {
        if ((' '+text+' ').includes(' '+term+' ')) return [60,32,12][i];
        if ((' '+text).includes(' '+term)) return [42,23,6][i];
        return term.length >= 3 && text.includes(term) ? [18,8,2][i] : 0;
      })));
      const score = scores.every(Boolean) ? scores.reduce((a,b)=>a+b) +
        (item.fields[0].startsWith(query) ? 35 : 0) : 0;
      return {item,score};
    }).filter(m=>m.score).sort((a,b)=>b.score-a.score).slice(0,7);
    list.replaceChildren();
    matches.forEach(({item},i) => {
      const option = document.createElement('div');
      option.id = 'course-match-'+i;
      option.setAttribute('role','option');
      const label = document.createElement('small');
      label.textContent = item.math ? 'Math '+item.math : 'Ch. '+item.chapter;
      option.append(label,item.title);
      option.addEventListener('click', () => {
        close();
        field.value = '';
        if (item.math) {
          field.focus();
          openMathLesson(item.math);
        } else {
          Shiny.setInputValue('chapter',item.chapter,{priority:'event'});
        }
      });
      list.append(option);
    });
    if (!matches.length) list.textContent = 'No matches. Try a shorter term or a chapter number.';
    list.hidden = false;
    field.setAttribute('aria-expanded','true');
    highlight(0);
  }
  field.addEventListener('input',suggest);
  field.addEventListener('focus',suggest);
  field.addEventListener('keydown',event => {
    if (event.key === 'Escape') {event.preventDefault();close();return;}
    if (['ArrowUp','ArrowDown'].includes(event.key)) {
      event.preventDefault();
      if (list.hidden) suggest();
      else highlight(active+(event.key === 'ArrowDown' ? 1 : -1));
    }
    if (event.key === 'Enter' && active >= 0) {
      event.preventDefault();
      list.children[active].click();
    }
  });
  document.addEventListener('keydown',event => {
    if (event.key === 'Escape' && menu.open) {
      menu.open = false;
      menu.querySelector('summary').focus();
    }
  });
  for (const type of ['click','focusin']) document.addEventListener(type,event => {
    if (!event.target.closest('.course-search')) close();
    if (!menu.contains(event.target) || (type === 'click' && event.target.closest('button'))) menu.open = false;
  });
});

// Keep the Shiny output element intact. Line labels are generated by CSS,
// so copying code.textContent preserves only the original source text.
function formatRCode(code) {
  const source = code.querySelector('.shiny-text-output') || code;
  if (!source.textContent || source.firstElementChild?.classList.contains('r-line')) return;
  const fragment = document.createDocumentFragment();
  const token = /#[^\n]*|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|`[^`]*`|(?:\d+\.?\d*|\.\d+)(?:[Ee][+-]?\d+)?[Li]?|[a-zA-Z_.][\w.]*|<<-|<-|->|==|!=|<=|>=|\|>|%[^%]*%|::|[=~+$*/^<>-]/g;
  source.textContent.split('\n').forEach((line,index) => {
    if (index) fragment.append('\n');
    const row = document.createElement('span');
    row.className = 'r-line';
    row.dataset.line = index + 1;
    let pos = 0;
    for (const match of line.matchAll(token)) {
      const word = match[0];
      row.append(line.slice(pos,match.index));
      pos = match.index + word.length;
      const kind = word.startsWith('#') ? 'comment' :
        /^["']/.test(word) ? 'string' :
        /^(?:\d|\.\d)/.test(word) ? 'number' :
        /^(TRUE|FALSE|NA|NaN|NULL|Inf|function|if|else|for|in|while|return|next|break|repeat)$/.test(word) ? 'keyword' :
        /^[A-Za-z_.`]/.test(word) ? (/^\s*\(/.test(line.slice(pos)) ? 'function' : '') : 'operator';
      if (!kind) row.append(word);
      else {
        const span = document.createElement('span');
        span.className = 'r-' + kind;
        span.textContent = word;
        row.append(span);
      }
    }
    row.append(line.slice(pos));
    fragment.append(row);
  });
  source.replaceChildren(fragment);
}
document.addEventListener('DOMContentLoaded', () => {
  const selector = '.code-block pre > code';
  document.querySelectorAll(selector).forEach(formatRCode);
  new MutationObserver(records => {
    for (const record of records) {
      const code = record.target.closest(selector);
      if (code) formatRCode(code);
      else for (const node of record.addedNodes) {
        if (node.nodeType === 1) node.querySelectorAll(selector).forEach(formatRCode);
      }
    }
  }).observe(document.body,{childList:true,subtree:true});
});

document.addEventListener('click', event => {
  const example = event.target.closest('[data-model-query]');
  if (example) Shiny.setInputValue('model_example',example.dataset.modelQuery,{priority:'event'});
});

// A saved exercise is scoped to this origin. Only an explicit submission
// updates a score. Opening a solution never triggers a grading event.
const exerciseStore = 'vgam-exercises-v2';
let storeDisabled = false;
function storageWarning() {
  storeDisabled = true;
  if (document.getElementById('exercise-storage-warning')) return;
  const warning = document.createElement('p');
  warning.id = 'exercise-storage-warning';
  warning.setAttribute('role','alert');
  warning.textContent = 'Browser storage is unavailable or unreadable. New progress will last only for this session.';
  document.querySelector('.topbar').after(warning);
}
function connectExercises() {
  let saved = {};
  try {
    const raw = localStorage.getItem(exerciseStore);
    if (raw) {
      saved = JSON.parse(raw);
      if (saved?.version !== 2) throw new Error('Unknown exercise format');
    } else {
      const legacy = JSON.parse(localStorage.getItem('vgam-course-progress') || '[]');
      saved = {legacy:Array.isArray(legacy) ? legacy : []};
    }
  } catch (_) { saved = {}; storageWarning(); }
  Shiny.addCustomMessageHandler('exerciseSave', state => {
    if (storeDisabled) return;
    try { localStorage.setItem(exerciseStore,JSON.stringify(state)); }
    catch (_) { storageWarning(); }
  });
  Shiny.addCustomMessageHandler('exerciseGo', openExercise);
  Shiny.setInputValue('exercise_restore',saved,{priority:'event'});
  new MutationObserver(() => renderLessonMath(document.getElementById('math_content')))
    .observe(document.getElementById('math_content'),{childList:true,subtree:true});
}
let exerciseNavigation = 0;
function openExercise(target) {
  const token = ++exerciseNavigation;
  const dialog = document.getElementById('math-library');
  if (target.math && (!dialog.open || !dialog.querySelector('[data-current^="m'+target.math+'."]')))
    openMathLesson(target.math);
  if (!target.math && dialog.open) dialog.close();
  function locate(tries) {
    if (token !== exerciseNavigation || tries > 100) return;
    if (!target.math && currentCourseChapter === target.lesson && target.lesson !== 'orientation') {
      const tab = findStudyTab('practice');
      if (tab && !tab.classList.contains('active')) tab.click();
    }
    if (target.lesson === 'orientation') {
      const practice = document.querySelector('.cover-practice');
      if (practice) practice.open = true;
    }
    const card = document.querySelector('[data-current="'+target.key+'"]');
    if (!card || !card.getClientRects().length) return setTimeout(()=>locate(tries+1),50);
    card.querySelector('legend').focus({preventScroll:true});
    card.scrollIntoView({block:'start',behavior:'instant'});
  }
  requestAnimationFrame(()=>locate(0));
}
document.addEventListener('click',event=>{
  const button=event.target.closest('[data-ex-action]');
  if(!button)return;
  const {exAction:action,exKey:key}=button.dataset;
  const card=button.closest('.exercise-card');
  if(action==='hint' || action==='solution'){
    const panel=document.getElementById(button.getAttribute('aria-controls'));
    panel.hidden=!panel.hidden;
    button.setAttribute('aria-expanded',String(!panel.hidden));
    if(action==='solution') button.textContent=panel.hidden?'View worked solution':'Hide worked solution';
    else button.lastChild.textContent=panel.hidden?' Get a hint':' Hide hint';
    return;
  }
  if(action==='retry'){
    const fields=card.querySelector('fieldset');
    fields.disabled=false;
    button.hidden=true;
    card.querySelector('[data-ex-action=submit]').hidden=false;
    const solution=card.querySelector('[data-ex-action=solution]');
    if(solution.getAttribute('aria-expanded')==='true')solution.click();
    const first=fields.querySelector('input:checked') || fields.querySelector('input');
    first.focus();
    if(first.type==='text')first.select();
    return;
  }
  if(action==='theory'){
    if(key.startsWith('m') && card.closest('dialog')) card.closest('.math-reader').scrollTop=0;
    else {
      const tab=findStudyTab('theory') || findStudyTab('background');
      if(tab)tab.click();
      (document.querySelector('.study-tabs') || document.getElementById('theory'))?.scrollIntoView();
    }
    return;
  }
  if(action==='reset' && !confirm(key==='all' ? 'Erase all course and mathematics progress in this browser?' : 'Erase all attempts and progress for this lesson?')) return;
  if(action==='reset' && key==='all'){
    try { localStorage.removeItem('vgam-last-chapter'); } catch (_) {}
  }
  if(action==='dashboard'){
    document.getElementById('math-library').close();
    window.scrollTo(0,0);
  }
  const message={action,key};
  if(action==='submit') {
    const field=card.querySelector('input[type=text]');
    message.value=field ? field.value : Array.from(card.querySelectorAll('input:checked'),el=>el.value);
  }
  Shiny.setInputValue('exercise_action',message,{priority:'event'});
});
document.addEventListener('keydown',event=>{
  if(event.key==='Enter' && event.target.matches('.exercise-card input')){
    event.preventDefault();
    event.target.closest('.exercise-card').querySelector('[data-ex-action=submit]:not([hidden])')?.click();
  }
});

// Remember initial values per mounted control. Resets never touch quiz answers,
// browser preferences, chapter position or the seed of a resampled experiment.
const labDefaults = new WeakMap();
$(document).on('shiny:bound', event => {
  const el = event.target;
  const card = el.closest('.lab-card');
  if (!card || event.bindingType !== 'input' ||
      !el.matches('select, input[type=number], .js-range-slider, .spread-lab input[type=checkbox]') ||
      el.closest('.exercise-card') || labDefaults.has(el)) return;
  const binding = event.binding;
  labDefaults.set(el, {binding, value: binding.getValue(el)});
  if (card.querySelector('.lab-restore')) return;
  const button = document.createElement('button');
  button.className = 'math-link lab-restore';
  button.type = 'button';
  button.textContent = 'Reset controls';
  button.addEventListener('click', () => {
    card.querySelectorAll('select, input[type=number], .js-range-slider, .spread-lab input[type=checkbox]').forEach(control => {
      const initial = labDefaults.get(control);
      if (initial) initial.binding.receiveMessage(control, {value: initial.value});
    });
  });
  card.prepend(button);
});

document.addEventListener('click', event => {
  const back = event.target.closest('.workflow-return');
  if (!back) return;
  const first = back.closest('.workflow').querySelector('.step-1');
  first.open = true;
  first.querySelector('summary').focus({preventScroll:true});
  first.scrollIntoView({block:'start'});
});
