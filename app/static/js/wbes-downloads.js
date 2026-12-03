// app/static/js/wbes-downloads.js
// Chart and map downloads, made in the browser from what is on screen.
//
// Every chart card carries a button from chart_download_button()
// (app/logic/chart_utils.R) whose data-chart attribute names its plotly or
// leaflet output. A chart offers a PNG image or an interactive HTML file; a map
// offers an interactive HTML file. The server is never asked, so a download
// costs no server time and needs no pandoc. Both files carry the description
// and the source line shown under the chart.
(function () {
  'use strict';

  var SOURCE = 'Source: World Bank Enterprise Surveys | Created by: Kwiz Computing Technologies';
  var mapValues = {};   // last leaflet render value per output id
  var fileText = {};    // library files already fetched, by URL
  var openMenuEl = null;

  // A map on screen cannot be turned back into its widget description, so keep
  // a copy of each map value as Shiny delivers it (before the widget mutates it).
  if (window.jQuery) {
    window.jQuery(document).on('shiny:value', function (e) {
      var el = document.getElementById(e.name);
      if (!el || !el.classList.contains('leaflet')) return;
      if (!e.value) { delete mapValues[e.name]; return; }
      try { mapValues[e.name] = JSON.parse(JSON.stringify(e.value)); } catch (err) { /* keep the last copy */ }
    });
  }

  // ---- names and text -------------------------------------------------------

  function plainText(s) {
    var d = document.createElement('div');
    d.innerHTML = String(s || '');
    return (d.textContent || '').replace(/\s+/g, ' ').trim();
  }

  function chartTitle(el, id) {
    var t = el && el.layout && el.layout.title;
    t = plainText(t && typeof t === 'object' ? t.text : t);
    if (t) return t;
    var box = el && el.closest('.chart-container, .map-container, .position-relative');
    var h = box && box.querySelector('h4, h5, h6');
    if (h && plainText(h.textContent)) return plainText(h.textContent);
    var card = el && el.closest('.card');
    h = card && card.querySelector('.card-header');
    if (h && plainText(h.textContent)) return plainText(h.textContent);
    return id.replace(/^.*-/, '').replace(/_/g, ' ');
  }

  function captionOf(el) {
    var box = el && el.closest('.chart-container, .map-container, .position-relative');
    return box && box.querySelector('.chart-caption');
  }

  // The caption's source line, without the description above it.
  function sourceLine(el) {
    var cap = captionOf(el);
    if (!cap) return SOURCE;
    var text = Array.prototype.filter.call(cap.childNodes, function (n) {
      return !(n.classList && n.classList.contains('chart-description'));
    }).map(function (n) { return n.textContent; }).join(' ');
    return plainText(text) || SOURCE;
  }

  // The one or two sentences saying what the chart shows ('' when it has none).
  function descriptionOf(el) {
    var cap = captionOf(el);
    var d = cap && cap.querySelector('.chart-description');
    return d ? plainText(d.textContent) : '';
  }

  function descriptionHtml(description) {
    return description ? '<div class="wbes-description">' + escapeHtml(description) + '</div>\n' : '';
  }

  function fileName(title, ext) {
    var d = new Date();
    var stamp = d.getFullYear() + String(d.getMonth() + 1).padStart(2, '0') + String(d.getDate()).padStart(2, '0');
    var slug = String(title).toLowerCase().replace(/[^a-z0-9]+/g, '_').replace(/^_+|_+$/g, '').slice(0, 60);
    return 'WBES_' + (slug || 'chart') + '_' + stamp + '.' + ext;
  }

  function escapeHtml(s) {
    return String(s).replace(/[&<>"']/g, function (c) {
      return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c];
    });
  }

  // Text placed inside a script element must not close it early.
  function scriptSafe(js) { return String(js).replace(/<\/(script)/gi, '<\\/$1'); }
  function jsonSafe(obj) { return JSON.stringify(obj).replace(/</g, '\\u003c'); }

  // ---- fetching the libraries the page already loaded ----------------------

  function pageScript(re) {
    var s = Array.prototype.find.call(document.scripts, function (x) { return x.src && re.test(x.src); });
    return s ? s.src : null;
  }

  function fetchText(url) {
    if (fileText[url]) return Promise.resolve(fileText[url]);
    return fetch(url, { credentials: 'same-origin' }).then(function (r) {
      if (!r.ok) throw new Error('could not load ' + url);
      return r.text();
    }).then(function (t) { fileText[url] = t; return t; });
  }

  function htmlPage(title, head, body) {
    return '<!DOCTYPE html>\n<html lang="en">\n<head>\n<meta charset="utf-8">\n' +
      '<meta name="viewport" content="width=device-width, initial-scale=1">\n' +
      '<title>' + escapeHtml(title) + '</title>\n' + head +
      '<style>html,body{margin:0;padding:0;background:#fff;' +
      'font-family:"Segoe UI",Arial,sans-serif}' +
      '.wbes-widget{width:100%;height:calc(100vh - 34px)}' +
      '.wbes-description{font-size:13px;line-height:1.45;color:#444;padding:8px 12px 0}' +
      '.wbes-source{font-size:12px;color:#555;padding:8px 12px;border-top:1px solid #dee2e6}</style>\n' +
      '</head>\n<body>\n' + body + '\n</body>\n</html>\n';
  }

  // ---- charts ---------------------------------------------------------------

  function figure(gd) {
    var json = window.Plotly && window.Plotly.Plots && window.Plotly.Plots.graphJson ?
      window.Plotly.Plots.graphJson(gd, false, 'keepall') :
      JSON.stringify({ data: gd.data, layout: gd.layout }, function (k, v) {
        return k.charAt(0) === '_' ? undefined : v;
      });
    var fig = JSON.parse(json);
    fig.layout = fig.layout || {};
    delete fig.layout.width;
    delete fig.layout.height;
    fig.layout.autosize = true;
    return fig;
  }

  function chartHtml(gd, title, source, description) {
    var lib = pageScript(/plotly[^/]*\.min\.js(\?|$)/);
    if (!lib) return Promise.reject(new Error('the chart library is not on this page'));
    return fetchText(lib).then(function (js) {
      var head = '<script>' + scriptSafe(js) + '</script>\n';
      var body = '<div id="chart" class="wbes-widget"></div>\n' + descriptionHtml(description) +
        '<div class="wbes-source">' + escapeHtml(source) + '</div>\n' +
        '<script>var fig = ' + jsonSafe(figure(gd)) + ';\n' +
        'Plotly.newPlot("chart", fig.data, fig.layout, {responsive: true, displaylogo: false});</script>';
      return new Blob([htmlPage(title, head, body)], { type: 'text/html' });
    });
  }

  // Splits text into lines no wider than maxWidth on the given canvas context.
  function wrapLines(ctx, text, maxWidth) {
    var lines = [], line = '';
    String(text || '').split(/\s+/).filter(Boolean).forEach(function (word) {
      var next = line ? line + ' ' + word : word;
      if (line && ctx.measureText(next).width > maxWidth) { lines.push(line); line = word; } else { line = next; }
    });
    if (line) lines.push(line);
    return lines;
  }

  function chartPng(gd, source, description) {
    var width = Math.max(gd.offsetWidth || 0, 800);
    var height = Math.max(gd.offsetHeight || 0, 450);
    var scale = 2;
    return window.Plotly.toImage(gd, { format: 'png', width: width, height: height, scale: scale })
      .then(function (url) {
        return new Promise(function (resolve, reject) {
          var img = new Image();
          img.onload = function () {
            var band = 30 * scale;
            var pad = 12 * scale;
            var lineHeight = 17 * scale;
            var descFont = (12 * scale) + 'px "Segoe UI", Arial, sans-serif';
            var canvas = document.createElement('canvas');
            canvas.width = img.width;
            var ctx = canvas.getContext('2d');
            ctx.font = descFont;
            var lines = wrapLines(ctx, description, img.width - 2 * pad);
            var descBand = lines.length ? lines.length * lineHeight + 8 * scale : 0;
            canvas.height = img.height + descBand + band;   // resizing resets the context
            ctx.fillStyle = '#ffffff';
            ctx.fillRect(0, 0, canvas.width, canvas.height);
            ctx.drawImage(img, 0, 0);
            ctx.fillStyle = '#444444';
            ctx.font = descFont;
            ctx.textBaseline = 'top';
            lines.forEach(function (l, i) { ctx.fillText(l, pad, img.height + 8 * scale + i * lineHeight); });
            ctx.fillStyle = '#555555';
            ctx.font = (11 * scale) + 'px "Segoe UI", Arial, sans-serif';
            ctx.textBaseline = 'middle';
            ctx.fillText(source, pad, img.height + descBand + band / 2, canvas.width - 2 * pad);
            canvas.toBlob(function (b) {
              if (b) resolve(b); else reject(new Error('the image could not be made'));
            }, 'image/png');
          };
          img.onerror = function () { reject(new Error('the image could not be made')); };
          img.src = url;
        });
      });
  }

  // ---- maps -------------------------------------------------------------------

  function asList(x) { return x == null ? [] : (Array.isArray(x) ? x : [x]); }

  function depFiles(deps) {
    var css = [], js = [];
    deps.forEach(function (d) {
      var base = d && d.src && d.src.href;
      if (!base) return;
      var url = function (f) { return new URL(base + '/' + (typeof f === 'object' ? f.src || f.href : f), document.baseURI).href; };
      asList(d.stylesheet).forEach(function (f) { css.push(url(f)); });
      asList(d.script).forEach(function (f) { js.push(url(f)); });
    });
    return { css: css, js: js };
  }

  function mapHtml(id, title, source, description) {
    var v = mapValues[id];
    if (!v) return Promise.reject(new Error('the map has not finished drawing yet'));
    var files = depFiles(v.deps || []);
    var widgets = pageScript(/htmlwidgets[^/]*\/htmlwidgets\.js(\?|$)/);
    if (!widgets) return Promise.reject(new Error('the map library is not on this page'));
    files.js.unshift(widgets);
    return Promise.all([Promise.all(files.css.map(fetchText)), Promise.all(files.js.map(fetchText))])
      .then(function (r) {
        var head = r[0].map(function (c) { return '<style>' + c.replace(/<\/(style)/gi, '<\\/$1') + '</style>\n'; }).join('') +
          r[1].map(function (j) { return '<script>' + scriptSafe(j) + '</script>\n'; }).join('');
        var body = '<div id="htmlwidget-wbes-map" class="leaflet html-widget wbes-widget"></div>\n' +
          descriptionHtml(description) +
          '<div class="wbes-source">' + escapeHtml(source) + '</div>\n' +
          '<script type="application/json" data-for="htmlwidget-wbes-map">' +
          jsonSafe({ x: v.x, evals: v.evals || [], jsHooks: v.jsHooks || [] }) + '</script>';
        return new Blob([htmlPage(title, head, body)], { type: 'text/html' });
      });
  }

  // ---- saving and feedback ----------------------------------------------------

  function save(blob, name) {
    var url = URL.createObjectURL(blob);
    var a = document.createElement('a');
    a.href = url;
    a.download = name;
    a.style.display = 'none';
    document.body.appendChild(a);
    a.click();
    a.remove();
    setTimeout(function () { URL.revokeObjectURL(url); }, 30000);
  }

  function toast(message) {
    var t = document.createElement('div');
    t.className = 'wbes-dl-toast';
    t.setAttribute('role', 'status');
    t.textContent = message;
    document.body.appendChild(t);
    setTimeout(function () { t.remove(); }, 5000);
  }

  function run(btn, work) {
    btn.disabled = true;
    btn.classList.add('wbes-busy');
    return work().catch(function (err) {
      toast('Download did not work: ' + (err && err.message ? err.message : err) + '. Please try again.');
    }).then(function () {
      btn.disabled = false;
      btn.classList.remove('wbes-busy');
    });
  }

  function download(btn, format) {
    var id = btn.getAttribute('data-chart');
    var el = document.getElementById(id);
    if (!el) { toast('This chart is not on the page.'); return; }
    var title = chartTitle(el, id);
    var source = sourceLine(el);
    var description = descriptionOf(el);
    if (el.classList.contains('leaflet')) {
      return run(btn, function () {
        return mapHtml(id, title, source, description).then(function (b) { save(b, fileName(title, 'html')); });
      });
    }
    if (!el.data || !el.data.length || !window.Plotly) { toast('This chart is still loading.'); return; }
    return run(btn, function () {
      var make = format === 'html' ? chartHtml(el, title, source, description) : chartPng(el, source, description);
      return make.then(function (b) { save(b, fileName(title, format === 'html' ? 'html' : 'png')); });
    });
  }

  // ---- the format menu (charts only) ----------------------------------------------

  function closeMenu(refocus) {
    if (!openMenuEl) return;
    var btn = openMenuEl._button;
    openMenuEl.remove();
    openMenuEl = null;
    if (refocus && btn) btn.focus();
  }

  function openMenu(btn) {
    closeMenu(false);
    var menu = document.createElement('div');
    menu.className = 'wbes-dl-menu';
    menu.setAttribute('role', 'menu');
    menu._button = btn;
    [['png', 'Image (PNG)'], ['html', 'Interactive chart (HTML)']].forEach(function (o) {
      var item = document.createElement('button');
      item.type = 'button';
      item.setAttribute('role', 'menuitem');
      item.textContent = o[1];
      item.addEventListener('click', function (e) {
        e.preventDefault();
        closeMenu(true);
        download(btn, o[0]);
      });
      menu.appendChild(item);
    });
    document.body.appendChild(menu);
    var r = btn.getBoundingClientRect();
    var w = menu.offsetWidth;
    menu.style.left = Math.max(8, Math.min(r.right - w, window.innerWidth - w - 8)) + 'px';
    menu.style.top = (r.bottom + 4 + menu.offsetHeight > window.innerHeight ?
      Math.max(8, r.top - 4 - menu.offsetHeight) : r.bottom + 4) + 'px';
    openMenuEl = menu;
    btn.setAttribute('aria-expanded', 'true');
    menu.firstChild.focus();
  }

  document.addEventListener('click', function (e) {
    var btn = e.target.closest && e.target.closest('.wbes-chart-download');
    if (openMenuEl && !(e.target.closest && e.target.closest('.wbes-dl-menu'))) {
      var wasOpenFor = openMenuEl._button;
      wasOpenFor.setAttribute('aria-expanded', 'false');
      closeMenu(false);
      if (btn === wasOpenFor) { e.preventDefault(); return; }
    }
    if (!btn) return;
    e.preventDefault();
    if (btn.getAttribute('data-kind') === 'map') download(btn, 'html');
    else openMenu(btn);
  });

  document.addEventListener('keydown', function (e) {
    if (!openMenuEl) return;
    var items = Array.prototype.slice.call(openMenuEl.querySelectorAll('[role="menuitem"]'));
    var i = items.indexOf(document.activeElement);
    if (e.key === 'Escape') { e.preventDefault(); openMenuEl._button.setAttribute('aria-expanded', 'false'); closeMenu(true); }
    else if (e.key === 'ArrowDown') { e.preventDefault(); items[(i + 1) % items.length].focus(); }
    else if (e.key === 'ArrowUp') { e.preventDefault(); items[(i - 1 + items.length) % items.length].focus(); }
    else if (e.key === 'Tab') { openMenuEl._button.setAttribute('aria-expanded', 'false'); closeMenu(false); }
  });

  window.addEventListener('resize', function () { closeMenu(false); });
  document.addEventListener('scroll', function () { closeMenu(false); }, true);

  var style = document.createElement('style');
  style.textContent =
    '.wbes-dl-menu{position:fixed;z-index:10000;background:#fff;border:1px solid #d0d7de;border-radius:6px;' +
    'box-shadow:0 6px 18px rgba(0,0,0,.15);padding:4px;display:flex;flex-direction:column;min-width:200px}' +
    '.wbes-dl-menu button{background:none;border:0;text-align:left;padding:8px 12px;border-radius:4px;' +
    'font-size:.875rem;color:#1f2933;cursor:pointer}' +
    '.wbes-dl-menu button:hover,.wbes-dl-menu button:focus{background:#e8f3f1;color:#1B6B5F;outline:none}' +
    '.wbes-chart-download.wbes-busy{cursor:progress;opacity:.6}' +
    '.wbes-dl-toast{position:fixed;z-index:10001;left:50%;bottom:24px;transform:translateX(-50%);' +
    'background:#1f2933;color:#fff;padding:10px 16px;border-radius:6px;font-size:.875rem;max-width:90vw}';
  document.head.appendChild(style);

  // For checks from the console and tests.
  window.wbesDownloads = { chartPng: chartPng, chartHtml: chartHtml, mapHtml: mapHtml, fileName: fileName };
})();
