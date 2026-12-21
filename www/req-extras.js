(function(){
  function tipEl(){var t=document.getElementById('gulab-tip');if(!t){t=document.createElement('div');t.id='gulab-tip';document.body.appendChild(t);}return t;}
  function place(e){var t=tipEl(),x=e.clientX+14,y=e.clientY+16,w=t.offsetWidth,h=t.offsetHeight;if(x+w>window.innerWidth-8)x=Math.max(8,e.clientX-w-14);if(y+h>window.innerHeight-8)y=Math.max(8,e.clientY-h-14);t.style.left=x+'px';t.style.top=y+'px';}
  document.addEventListener('mouseover',function(e){var n=e.target.closest&&e.target.closest('.req-st-has-flag,.req-mg-badge');if(!n)return;var t=tipEl();t.textContent=n.getAttribute('data-tip')||'';t.style.display='block';place(e);});
  document.addEventListener('mousemove',function(e){var n=e.target.closest&&e.target.closest('.req-st-has-flag,.req-mg-badge');if(n)place(e);});
  document.addEventListener('mouseout',function(e){var n=e.target.closest&&e.target.closest('.req-st-has-flag,.req-mg-badge');if(n)tipEl().style.display='none';});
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
  // v1.6.15 merged-request badges; map = {Record ID: {m:{text,tip}, e:{text,tip}}}; column indexes are -1 when absent.
  window.gulabMergeBadges=function(table,map,ic,sc,ec,dc){
    function node(r,c){return(c<0||!table.column(c).visible())?null:table.cell(r,c).node();}
    function add(td,b){if(td&&b)$('<span class="req-mg-badge"></span>').text(b.text).attr('data-tip',b.tip).appendTo(td);}
    function run(){
      table.rows({page:'current'}).every(function(){
        var d=this.data(),id=String(d[ic]==null?'':d[ic]).replace(/<[^>]*>/g,'').trim(),r=this.index(),m=map[id];
        [sc,ec,dc].forEach(function(c){var n=node(r,c);if(n)$(n).find('.req-mg-badge').remove();});
        if(!m)return;
        if(m.m)add(node(r,sc),m.m);
        if(m.e)add(node(r,ec)||node(r,dc),m.e);
      });
    }
    table.off('draw.mgbadge').on('draw.mgbadge',function(){setTimeout(run,0);});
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

// v1.6.0 Requisitions status filter: compact count button + vertical checkbox popover that mirrors / drives the hidden selectize.
(function(){
  var ACTIVE=['Requested','Needs Info','Open','Pending','Approved','PO(s) Created','PO(s) Dispatched','Partially Dispatched','Partially Received','PO(s) Partially Completed'];
  function sz(root){var s=root.querySelector('.req-sf-native select');return s&&s.selectize;}
  function sync(root){var z=sz(root);if(!z)return;var v=z.items.filter(function(x){return x!=='All requests';});
    root.querySelectorAll('.req-sf-opt input').forEach(function(cb){cb.checked=v.indexOf(cb.value)>-1;});
    var b=root.querySelector('.req-sf-btn');b.querySelector('.req-sf-label').textContent=v.length?('Status: '+v.length+' selected'):'Status: All';b.classList.toggle('has-sel',v.length>0);}
  function setVal(root,arr){var z=sz(root);if(!z)return;z.setValue(arr);sync(root);}
  function close(root){root.classList.remove('is-open');root.querySelector('.req-sf-panel').style.display='none';}
  function open(root){sync(root);root.classList.add('is-open');root.querySelector('.req-sf-panel').style.display='block';}
  document.addEventListener('click',function(e){
    var root=e.target.closest&&e.target.closest('.req-sf');
    document.querySelectorAll('.req-sf.is-open').forEach(function(r){if(r!==root)close(r);});
    if(!root)return;
    if(e.target.closest('.req-sf-btn')){root.classList.contains('is-open')?close(root):open(root);return;}
    var q=e.target.closest('.req-sf-quick button');
    if(q){var k=q.getAttribute('data-q');
      if(k==='active')setVal(root,ACTIVE);
      else if(k==='clear')setVal(root,[]);
      else setVal(root,Array.prototype.map.call(root.querySelectorAll('.req-sf-opt input'),function(c){return c.value;}).filter(function(v){return v!=='My requests'&&ALLVIEWS.indexOf(v)<0;}));}
  });
  var ALLVIEWS=['My requests','Orders handled by me','Project needs review','Legacy records','Unfulfilled requisitions','My unfulfilled requisitions','Delivery follow-up','Missing expected delivery'];
  document.addEventListener('change',function(e){
    var cb=e.target;if(!(cb.matches&&cb.matches('.req-sf-opt input')))return;var root=cb.closest('.req-sf');
    var v=Array.prototype.filter.call(root.querySelectorAll('.req-sf-opt input'),function(c){return c.checked;}).map(function(c){return c.value;});
    setVal(root,v);});
  document.addEventListener('keydown',function(e){if(e.key==='Escape')document.querySelectorAll('.req-sf.is-open').forEach(close);});
  if(window.jQuery)jQuery(document).on('change','.req-sf-native select',function(){var r=this.closest('.req-sf');if(r)sync(r);});
  function boot(){document.querySelectorAll('.req-sf').forEach(sync);}
  setInterval(boot,1500);
})();
