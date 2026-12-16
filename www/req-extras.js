(function(){
  function tipEl(){var t=document.getElementById('gulab-tip');if(!t){t=document.createElement('div');t.id='gulab-tip';document.body.appendChild(t);}return t;}
  function place(e){var t=tipEl(),x=e.clientX+14,y=e.clientY+16,w=t.offsetWidth,h=t.offsetHeight;if(x+w>window.innerWidth-8)x=Math.max(8,e.clientX-w-14);if(y+h>window.innerHeight-8)y=Math.max(8,e.clientY-h-14);t.style.left=x+'px';t.style.top=y+'px';}
  document.addEventListener('mouseover',function(e){var n=e.target.closest&&e.target.closest('.req-st-has-flag');if(!n)return;var t=tipEl();t.textContent=n.getAttribute('data-tip')||'';t.style.display='block';place(e);});
  document.addEventListener('mousemove',function(e){var n=e.target.closest&&e.target.closest('.req-st-has-flag');if(n)place(e);});
  document.addEventListener('mouseout',function(e){var n=e.target.closest&&e.target.closest('.req-st-has-flag');if(n)tipEl().style.display='none';});
  // "!" flag on the Status cell of canceled / denied / merged requests; map = {Record ID: text}
  window.gulabStatusFlags=function(table,map,sc,ic,amber){
    amber=amber||{};
    function run(){
      table.rows({page:'current'}).every(function(){
        var d=this.data(),id=String(d[ic]==null?'':d[ic]).replace(/<[^>]*>/g,'').trim(),t=map[id],td=table.cell(this.index(),sc).node();
        if(!td)return;var $td=$(td);$td.find('.req-st-flag').remove();$td.removeClass('req-st-has-flag').removeAttr('data-tip');
        if(t){$td.addClass('req-st-has-flag').attr('data-tip',t).append('<span class="req-st-flag'+(amber[id]?' amber':'')+'">!</span>');}
      });
    }
    table.off('draw.stflag').on('draw.stflag',function(){setTimeout(run,0);});
    setTimeout(run,0);setTimeout(run,300);
  };
  function toast(msg){var t=document.getElementById('gulab-toast');if(!t){t=document.createElement('div');t.id='gulab-toast';document.body.appendChild(t);}t.textContent=msg;t.style.display='block';clearTimeout(t._h);t._h=setTimeout(function(){t.style.display='none';},1400);}
  function fallbackCopy(v){var a=document.createElement('textarea');a.value=v;a.style.position='fixed';a.style.opacity='0';document.body.appendChild(a);a.select();try{document.execCommand('copy');}catch(_){}document.body.removeChild(a);}
  document.addEventListener('click',function(e){
    var b=e.target.closest&&e.target.closest('.copy-btn');if(!b)return;e.preventDefault();e.stopPropagation();
    var v=b.getAttribute('data-copy')||'';
    function done(){b.classList.add('copied');setTimeout(function(){b.classList.remove('copied');},1000);toast('Copied');}
    if(navigator.clipboard&&window.isSecureContext){navigator.clipboard.writeText(v).then(done,function(){fallbackCopy(v);done();});}else{fallbackCopy(v);done();}
  },true);
})();
