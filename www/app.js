document.addEventListener('click', async function(event) {
  const chapter = event.target.closest('[data-chapter]');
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
  const tab=root.querySelector('.nav a[data-value="'+link.dataset.studyTab+'"]');
  if(tab){tab.click();tab.scrollIntoView({block:'nearest',inline:'nearest'});root.scrollIntoView({behavior:matchMedia('(prefers-reduced-motion: reduce)').matches?'instant':'smooth',block:'start'});}
});
