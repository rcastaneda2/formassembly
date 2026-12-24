function faPick(e){var r=e.target.closest('tr.pick');if(!r)return;if(e.type==='keydown'){if(e.key!=='Enter'&&e.key!==' ')return;e.preventDefault();}
  Shiny.setInputValue(r.closest('table').dataset.input,r.dataset.key,{priority:'event'});}
document.addEventListener('click',faPick);document.addEventListener('keydown',faPick);
