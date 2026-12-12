/* Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3. */
/* v1.2.0 · Menú lateral único de Allqu Ayllu.
   El menú no reemplaza las pestañas de Shiny: las activa. Así cada programa
   conserva su lógica y sus entradas (input$...) sin cambios. */
(function () {
  'use strict';
  var AYUDA = ['guia', 'casos', 'acerca'];

  function esc(v) { return (window.CSS && CSS.escape) ? CSS.escape(v) : String(v).replace(/"/g, '\\"'); }
  function panel(valor, dentro) {
    return (dentro || document).querySelector('.tab-pane[data-value="' + esc(valor) + '"]');
  }
  function enlaceEn(scope, valor) {
    if (!scope) return null;
    return scope.querySelector('ul.nav a[data-value="' + esc(valor) + '"]');
  }
  function mostrar(a) {
    if (!a) return false;
    if (a.classList.contains('active')) return true;
    if (window.bootstrap && bootstrap.Tab) bootstrap.Tab.getOrCreateInstance(a).show();
    else a.click();
    return true;
  }
  /* Nivel 3: primero dentro de la pantalla; si no aparece ahí, en todo el programa. */
  function enlace3(pane0, p1, p2) {
    var a = null;
    if (pane0) pane0.querySelectorAll('.tab-pane[data-value="' + esc(p1) + '"]').forEach(function (pn) {
      if (!a) a = enlaceEn(pn, p2);
    });
    return a || enlaceEn(pane0, p2);
  }
  function nav1() { return document.getElementById('suite_programa'); }

  function irA(ruta) {
    document.querySelectorAll('.suite-menu-grupo.abierto-manual').forEach(function (g) { g.classList.remove('abierto-manual'); });
    var p = ruta.split('|');
    var a1 = nav1() && nav1().querySelector('a[data-value="' + esc(p[0]) + '"]');
    mostrar(a1);
    if (p.length > 1) {
      var pane0 = panel(p[0]);
      mostrar(enlaceEn(pane0, p[1]));
      if (p.length > 2) mostrar(enlace3(pane0, p[1], p[2]));
    }
    window.scrollTo(0, 0);
    if (window.innerWidth < 900) document.body.classList.add('suite-menu-cerrado');
    setTimeout(sincronizar, 60);
  }

  /* Marca y oculta las pestañas que el menú ya representa. */
  function prepararPestanas() {
    document.querySelectorAll('.suite-menu-lateral a[data-ruta]').forEach(function (l) {
      var p = l.getAttribute('data-ruta').split('|');
      if (p.length < 2) return;
      var pane0 = panel(p[0]);
      var a = p.length === 2 ? enlaceEn(pane0, p[1]) : enlace3(pane0, p[1], p[2]);
      var ul = a && a.closest('ul.nav');
      if (ul) {
        ul.classList.add('suite-nav-oculta'); ul.setAttribute('data-suite-nivel', String(p.length));
        if (p.length === 3) ul.setAttribute('data-suite-padre', p[1]);
      }
    });
  }

  function activo(ul) {
    var a = ul && ul.querySelector('a.nav-link.active, a.active');
    return a ? a.getAttribute('data-value') : null;
  }

  function sincronizar() {
    var menu = document.querySelector('.suite-menu-lateral');
    if (!menu) return;
    prepararPestanas(); // algunas pantallas se dibujan después (renderUI)
    var p0 = activo(nav1());
    if (!p0) return;
    var ruta = [p0];
    if (AYUDA.indexOf(p0) < 0) {
      var pane0 = panel(p0);
      var p1 = activo(pane0 && pane0.querySelector('ul.nav[data-suite-nivel="2"]'));
      if (p1) {
        ruta.push(p1);
        var p2 = activo(pane0.querySelector('ul.nav[data-suite-nivel="3"][data-suite-padre="' + esc(p1) + '"]'));
        if (p2) ruta.push(p2);
      }
    }
    var grupo = AYUDA.indexOf(p0) >= 0 ? 'ayuda' : p0;
    menu.querySelectorAll('.suite-menu-grupo').forEach(function (g) {
      g.classList.toggle('abierto', g.getAttribute('data-grupo') === grupo || g.classList.contains('abierto-manual'));
      g.classList.toggle('actual', g.getAttribute('data-grupo') === grupo);
    });
    menu.querySelectorAll('a[data-ruta]').forEach(function (l) { l.classList.remove('activo'); });
    menu.querySelectorAll('.suite-menu-item').forEach(function (li) { li.classList.remove('abierto'); });
    var r2 = AYUDA.indexOf(p0) >= 0 ? p0 : ruta.slice(0, 2).join('|');
    var l2 = menu.querySelector('a[data-ruta="' + esc(r2) + '"]');
    if (l2) { l2.classList.add('activo'); l2.closest('.suite-menu-item').classList.add('abierto'); }
    if (ruta.length > 2) {
      var l3 = menu.querySelector('a[data-ruta="' + esc(ruta.join('|')) + '"]');
      if (l3) l3.classList.add('activo');
    }
  }

  function iniciar() {
    if (window.__allquMenuLateral) return;
    var menu = document.querySelector('.suite-menu-lateral');
    if (!menu || !nav1()) return;
    window.__allquMenuLateral = true;
    document.body.classList.add('suite-con-menu');
    if (window.innerWidth < 900) document.body.classList.add('suite-menu-cerrado');
    prepararPestanas();
    menu.addEventListener('click', function (ev) {
      var l = ev.target.closest('a[data-ruta]');
      if (l) { ev.preventDefault(); irA(l.getAttribute('data-ruta')); return; }
      var t = ev.target.closest('.suite-menu-grupo-titulo');
      if (t) {
        var g = t.closest('.suite-menu-grupo');
        var abrir = !g.classList.contains('abierto');
        g.classList.toggle('abierto', abrir);
        g.classList.toggle('abierto-manual', abrir && !g.classList.contains('actual'));
      }
    });
    var tg = document.querySelector('.suite-menu-toggle');
    if (tg) tg.addEventListener('click', function () { document.body.classList.toggle('suite-menu-cerrado'); });
    document.addEventListener('shown.bs.tab', function () { setTimeout(sincronizar, 20); });
    var pend = null;
    if (window.jQuery) jQuery(document).on('shiny:value', function () {
      clearTimeout(pend); pend = setTimeout(sincronizar, 150);
    });
    sincronizar();
  }

  document.addEventListener('DOMContentLoaded', function () { setTimeout(iniciar, 50); });
  if (window.jQuery) jQuery(document).on('shiny:connected', function () { setTimeout(iniciar, 50); setTimeout(sincronizar, 400); });
})();
