// Click-to-sort for the app's own HTML tables (2026-12-29).
// DT tables sort themselves; this covers every other table on screen: the
// options table, the hypothesis matrix, the position matrix, the decision log,
// Root Cause's causes, the Problem tab's report tables, the Tokens and Call
// timings tables and so on. Click a header to sort by that column; click it
// again to reverse. Numbers sort as numbers (marks such as ★ ⚑ ✎ % ₹ $ and
// thousands separators are ignored); everything else sorts alphabetically with
// numbers inside text in natural order. Equal values keep their original order.
// Left alone: DT tables, tables with class "no-sort", tables whose body has
// merged rows (rowspan), header rows, and rows with class "no-sort" (they stay
// at the bottom). Sorting changes only what is on screen: reports and
// downloads are not affected.
(function () {
  function headerRow(table) {
    if (table.tHead && table.tHead.rows.length) return table.tHead.rows[table.tHead.rows.length - 1];
    var r = table.rows[0];
    return r && r.querySelector('th') && !r.querySelector('td') ? r : null;
  }
  function cellText(row, col) {
    var i = 0;                                   // honour colspan in the row
    for (var k = 0; k < row.cells.length; k++) {
      var span = row.cells[k].colSpan || 1;
      if (col < i + span) { var c = row.cells[k]; return (c.getAttribute('data-sort') || c.innerText || '').trim(); }
      i += span;
    }
    return '';
  }
  function asNumber(t) {
    var s = t.replace(/[\u2605\u2691\u270e%\u20b9$,\s]|&nbsp;/g, '').replace(/^\+/, '');
    if (s === '' || !/^-?\d*\.?\d+(e-?\d+)?$/i.test(s)) return null;
    var n = Number(s); return isFinite(n) ? n : null;
  }
  var EMPTY = { '': 1, '\u00b7': 1, '\u2014': 1, '-': 1, 'NA': 1 };
  document.addEventListener('click', function (ev) {
    var th = ev.target.closest('th');
    if (!th || ev.target.closest('a, button, input, select, textarea, label')) return;
    var table = th.closest('table');
    if (!table || table.classList.contains('dataTable') || table.classList.contains('no-sort') || table.closest('.dataTables_wrapper')) return;
    var hr = headerRow(table);
    if (!hr || th.parentElement !== hr) return;
    var col = 0;
    for (var k = 0; k < hr.cells.length && hr.cells[k] !== th; k++) col += hr.cells[k].colSpan || 1;
    var body = table.tBodies[0];
    if (!body) return;
    var all = Array.prototype.slice.call(body.rows);
    var rows = all.filter(function (r) { return r !== hr && !r.classList.contains('no-sort') && r.querySelector('td'); });
    var fixed = all.filter(function (r) { return r !== hr && rows.indexOf(r) < 0; });
    if (rows.length < 2) return;
    if (rows.some(function (r) { return Array.prototype.some.call(r.cells, function (c) { return (c.rowSpan || 1) > 1; }); })) return;
    var dir = th.getAttribute('data-sort-dir') === 'asc' ? 'desc' : 'asc';
    Array.prototype.forEach.call(hr.cells, function (c) { c.removeAttribute('data-sort-dir'); });
    th.setAttribute('data-sort-dir', dir);
    var keyed = rows.map(function (r, i) { var t = cellText(r, col); return { r: r, i: i, t: t, n: asNumber(t), e: EMPTY[t] === 1 }; });
    var numeric = keyed.some(function (k) { return k.n !== null; }) && keyed.every(function (k) { return k.n !== null || k.e; });
    keyed.sort(function (a, b) {
      if (a.e !== b.e) return a.e ? 1 : -1;      // blanks always last
      var c = numeric ? (a.n === null || b.n === null ? 0 : a.n - b.n)
                      : a.t.localeCompare(b.t, undefined, { numeric: true, sensitivity: 'base' });
      if (dir === 'desc') c = -c;
      return c || (a.i - b.i);
    });
    keyed.forEach(function (k) { body.appendChild(k.r); });
    fixed.forEach(function (r) { body.appendChild(r); });
  });
})();
