(function(){
  var open=false;
  function panel(){return document.getElementById('nb_panel');}
  function show(v){var p=panel();if(!p)return;p.style.display=v?'block':'none';}
  function close(){if(!open)return;open=false;show(false);if(window.Shiny)Shiny.setInputValue('notice_closed',Date.now(),{priority:'event'});}
  document.addEventListener('click',function(e){
    var btn=e.target.closest&&e.target.closest('#nb_btn');
    if(btn){e.preventDefault();if(open){close();}else{open=true;show(true);}return;}
    var it=e.target.closest&&e.target.closest('.nb-item');
    if(it){e.preventDefault();var pg=it.getAttribute('data-page');close();if(pg&&window.Shiny)Shiny.setInputValue('notice_go',pg,{priority:'event'});return;}
    if(open&&!(e.target.closest&&e.target.closest('#nb_panel')))close();
  });
  document.addEventListener('keydown',function(e){if(e.key==='Escape')close();});
  if(window.jQuery)jQuery(document).on('shiny:value',function(e){if(e.name==='notice_bell'&&open)setTimeout(function(){show(true);},0);});
})();
