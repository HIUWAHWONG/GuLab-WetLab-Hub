(function () {
  'use strict';
  if (window.gulabListLayout) return;
  window.gulabListLayout = true;
  var timer, watchedRoot, sizeObserver;
  var geometry = new WeakMap();
  function schedule() { clearTimeout(timer); timer = setTimeout(layout, 85); }
  function visible(el) { return !!el.getClientRects().length && getComputedStyle(el).visibility !== 'hidden'; }
  function layout() {
    var root = document.getElementById('main_page');
    if (!root) return;
    var heading = root.querySelector('.page-header h1');
    var title = heading ? heading.textContent.trim() : '';
    var enabled = !!title && title !== 'Dashboard';
    root.classList.toggle('gulab-list-page', enabled);
    root.classList.toggle('gulab-inventory-page', title === 'Inventory');
    if (!enabled) return;
    // Preserve compacted explanations as tooltips; source data is never changed.
    root.querySelectorAll('.metric-card').forEach(function(card) {
      var helper = card.querySelector('.metric-helper');
      if (helper) card.title = helper.textContent.trim();
    });
    root.querySelectorAll('.req-project-line').forEach(function(line) {
      var period = line.querySelector('.req-project-period');
      if (period) line.title = period.textContent.trim();
    });
    var finder = root.querySelector('.inventory-global-find');
    if (finder) { var help = finder.querySelector(':scope > p'); if (help) finder.title = help.textContent.trim(); }
    var tasks = root.querySelector('.inventory-task-controls');
    if (tasks) { var issue = tasks.querySelector('select'); tasks.classList.toggle('gulab-default-task', !!issue && issue.value === 'all'); }
    var switcher = root.querySelector('.inventory-switcher');
    if (tasks && switcher && tasks.parentElement === switcher.parentElement && !tasks.closest('.gulab-inventory-filters')) {
      var filters = document.createElement('div'); filters.className = 'gulab-inventory-filters';
      tasks.parentElement.insertBefore(filters, tasks); filters.appendChild(tasks); filters.appendChild(switcher);
    }
    if (!window.jQuery || !jQuery.fn.dataTable) return;
    var scroller = root.closest('.content-wrap');
    var bottom = Math.min(window.innerHeight, scroller ? scroller.getBoundingClientRect().bottom : window.innerHeight) - 15;
    root.querySelectorAll('.dataTables_wrapper').forEach(function(wrapper) {
      if (!visible(wrapper) || wrapper.closest('.modal,.record-drawer,.drawer-backdrop')) return;
      var body = wrapper.querySelector('.dataTables_scrollBody');
      var table = body && body.querySelector('table.dataTable');
      if (!body || !table || !jQuery.fn.dataTable.isDataTable(table)) return;
      var api = jQuery(table).DataTable();
      var footer = Math.max(24, wrapper.getBoundingClientRect().bottom - body.getBoundingClientRect().bottom);
      var top = body.getBoundingClientRect().top + (scroller ? scroller.scrollTop : 0);
      var height = Math.max(210, Math.floor(bottom - top - footer - 8));
      body.style.setProperty('--gulab-list-height', height + 'px');
      body.classList.add('gulab-list-scroll');
      var settings = api.settings()[0];
      settings.oScroll.sY = height + 'px';
      settings.oScroll.bCollapse = false;
      var key = height + ':' + Math.round(wrapper.getBoundingClientRect().width);
      if (geometry.get(table) !== key) {
        geometry.set(table, key);
        api.columns.adjust();
      }
    });
  }
  function bind() {
    var root = document.getElementById('main_page');
    if (!root) return setTimeout(bind, 100);
    if (watchedRoot === root) return;
    watchedRoot = root;
    new MutationObserver(function(records) {
      if (records.some(function(r) { return !r.target.closest || !r.target.closest('.dataTables_wrapper'); })) schedule();
    }).observe(root, {childList:true, subtree:true});
    if (window.ResizeObserver) {
      sizeObserver = new ResizeObserver(schedule);
      sizeObserver.observe(root.closest('.content-wrap') || document.body);
    }
    if (window.jQuery) {
      jQuery(document).on('shiny:value.gulabList init.dt.gulabList draw.dt.gulabList shown.bs.tab.gulabList shown.bs.collapse.gulabList', schedule);
    }
    root.addEventListener('toggle', schedule, true);
    root.addEventListener('change', schedule, true);
    window.addEventListener('resize', schedule);
    schedule();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', bind);
  else bind();
})();
