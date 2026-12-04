(function () {
  function setType() {
    if (window.jQuery && jQuery.fn && jQuery.fn.dataTable && jQuery.fn.dataTable.ext) {
      jQuery.fn.dataTable.ext.type.order['string-pre'] = function (s) { s = (s === null || s === undefined) ? '' : String(s); return s === '' ? '￿' : s.toLowerCase(); };
      return true;
    }
    return false;
  }
  if (!setType()) { var n = 0, h = setInterval(function () { if (setType() || ++n > 200) clearInterval(h); }, 50); }
  function sync() {
    document.querySelectorAll('.dataTables_wrapper').forEach(function (w) {
      var hd = w.querySelector('.dataTables_scrollHead table'), bd = w.querySelector('.dataTables_scrollBody table'); if (!hd || !bd) return;
      var row = bd.querySelector('tbody tr'); if (!row) return;
      var tds = row.children, ths = hd.querySelectorAll('thead th'); if (tds.length !== ths.length) return;
      var total = 0;
      for (var i = 0; i < ths.length; i++) { var wd = tds[i].getBoundingClientRect().width; ths[i].style.width = wd + 'px'; ths[i].style.minWidth = wd + 'px'; ths[i].style.maxWidth = wd + 'px'; total += wd; }
      hd.style.tableLayout = 'fixed'; hd.style.width = total + 'px';
    });
  }
  var t = null;
  function adjust() {
    clearTimeout(t);
    t = setTimeout(function () { try { jQuery(jQuery.fn.dataTable.tables(true)).DataTable().columns.adjust(); } catch (e) {} sync(); }, 120);
  }
  document.addEventListener('DOMContentLoaded', function () {
    jQuery(document).on('shown.bs.tab shown.bs.collapse init.dt draw.dt', adjust);
    jQuery(window).on('resize', adjust);
  });
})();
