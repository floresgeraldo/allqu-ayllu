/* Allqu Ayllu · Código y documentos elaborados por ChatGPT (OpenAI) y Claude (Anthropic) bajo la dirección de Geraldo César Flores Suárez. Licencia GPL-3. */

if (window.Shiny) {
  Shiny.addCustomMessageHandler('allqu-trigger-download', function (message) {
    var el = document.getElementById(message.id);
    if (!el) return;
    // Preferir navegación directa al href que Shiny asigna al downloadLink.
    // Esto evita bloqueos de clics programáticos sobre elementos invisibles.
    var href = el.getAttribute('href');
    if (href) {
      window.location.assign(href);
    } else {
      el.click();
    }
  });
}


/* =========================================================
   v1.0.0. interacción robusta compartida
   ========================================================= */
window.allquRemoveDrawerBackdrop = function() {
  document.querySelectorAll('.allqu-drawer-backdrop').forEach(function(el){ el.remove(); });
};

window.closeDrawer = function(id) {
  var el = document.getElementById(id);
  if (el) el.classList.remove('drawer-abierto');
  var anyOpen = document.querySelector('.drawer-config.drawer-abierto');
  if (!anyOpen) window.allquRemoveDrawerBackdrop();
};

window.toggleDrawer = function(id) {
  var el = document.getElementById(id);
  if (!el) return;

  var opening = !el.classList.contains('drawer-abierto');
  document.querySelectorAll('.drawer-config.drawer-abierto').forEach(function(other) {
    if (other !== el) other.classList.remove('drawer-abierto');
  });
  window.allquRemoveDrawerBackdrop();

  if (opening) {
    var backdrop = document.createElement('div');
    backdrop.className = 'allqu-drawer-backdrop';
    backdrop.setAttribute('data-drawer-target', id);
    backdrop.addEventListener('click', function(){ window.closeDrawer(id); });
    document.body.appendChild(backdrop);
    el.classList.add('drawer-abierto');
    el.scrollTop = 0;
  } else {
    el.classList.remove('drawer-abierto');
  }
};

function allquHatunRouteFallback(button) {
  if (!button || !button.id) return false;
  var map = {
    'ir_mixtos': 'mixtos',
    'ir_perfiles': 'perfiles',
    'ir_mecanismos': 'mecanismos',
    'ir_longitudinal': 'longitudinal'
  };
  var key = Object.keys(map).find(function(k){ return button.id === k || button.id.endsWith('-' + k); });
  if (!key) return false;
  var pane = button.closest('.suite-program-pane[data-program="hatun"]');
  if (!pane) return false;
  var link = pane.querySelector('.suite-manual-sidebar .nav-link[data-value="' + map[key] + '"]');
  if (link) {
    link.click();
    setTimeout(function(){
      allquSyncRoutePanels(pane);
      allquUpdateGuidedNav(pane);
      allquNotifyResize();
    }, 30);
    return true;
  }
  return false;
}


document.addEventListener('DOMContentLoaded', function () {
  document.body.classList.add('suite-integrated');
  setTimeout(function () {
    allquSyncAllRoutes();
    allquUpdateAllGuidedNav();
    allquUpdateActiveProgramStrip();
  }, 0);
});

function allquCloseSidebars(exceptLayout) {
  document.querySelectorAll('.suite-module-layout.suite-sidebar-open').forEach(function (layout) {
    if (layout !== exceptLayout) layout.classList.remove('suite-sidebar-open');
  });
}

function allquToggleSidebar(button) {
  var page = button.closest('.suite-module-page');
  var sidebar = page ? page.querySelector('.suite-manual-sidebar') : null;
  if (!sidebar) return;
  var layout = sidebar.closest('.suite-module-layout');
  if (!layout) return;
  var willOpen = !layout.classList.contains('suite-sidebar-open');
  allquCloseSidebars(layout);
  layout.classList.toggle('suite-sidebar-open', willOpen);
}

function allquProjectDrawer(open) {
  var drawer = document.getElementById('suite-project-drawer');
  if (!drawer) return;
  drawer.classList.toggle('suite-project-open', !!open);
}


function allquActiveProgramValue() {
  var active = document.querySelector('.navbar-nav .nav-link.active');
  if (!active) return 'allqucha';
  var value = (active.getAttribute('data-value') || '').trim().toLowerCase();
  if (value) return value;
  var text = (active.textContent || '').toLowerCase();
  if (text.indexOf('yupaq') >= 0) return 'yupaq';
  if (text.indexOf('hatun') >= 0) return 'hatun';
  if (text.indexOf('allqucha') >= 0) return 'allqucha';
  return 'allqu';
}

function allquActiveProgramPane() {
  var value = allquActiveProgramValue();
  return document.querySelector('.suite-program-pane[data-program="' + value + '"]');
}

function allquUpdateActiveProgramStrip() {
  var value = allquActiveProgramValue();
  var isGlobalPage = ['guia', 'casos', 'acerca'].indexOf(value) >= 0;

  // Guía, Casos y Acerca de pertenecen a la suite completa, no a un programa.
  // Por eso no deben heredar la barra secundaria del último módulo activo.
  document.body.classList.toggle('suite-global-page', isGlobalPage);

  var info = {
    allqucha: ['Allqucha', 'Preparación de datos y construcción de variables'],
    allqu: ['Allqu', 'Análisis estadístico para investigadores'],
    hatun: ['Hatun Allqu', 'Modelamiento avanzado guiado'],
    yupaq: ['Yupaq Allqu', 'Evidencias de validez y confiabilidad'],
    tariq: ['Allqu Tariq', 'Conversión de datos y proyectos Allqu']
  }[value];

  if (!info) return;
  document.querySelectorAll('.suite-active-program-name').forEach(function (el) { el.textContent = info[0]; });
  // v1.2.0: cada programa tiene su perrito.
  document.querySelectorAll('.suite-top-mascot').forEach(function (img) { img.src = 'perritos/' + value + '.png'; });
  document.querySelectorAll('.suite-active-program-description').forEach(function (el) { el.textContent = info[1]; });
}

function allquStepLinks(pane) {
  if (!pane) return [];
  return Array.from(pane.querySelectorAll('.suite-manual-sidebar .nav-link')).filter(function (link) {
    var value = (link.getAttribute('data-value') || '').toLowerCase();
    var text = (link.textContent || '').trim().toLowerCase();
    return value !== 'acerca' && text.indexOf('acerca de') !== 0;
  });
}

function allquCurrentStepIndex(links) {
  var idx = links.findIndex(function (link) {
    return link.classList.contains('active') || link.getAttribute('aria-selected') === 'true';
  });
  return idx < 0 ? 0 : idx;
}

function allquCurrentRouteValue(pane) {
  var links = allquStepLinks(pane);
  if (!links.length) return null;
  var idx = allquCurrentStepIndex(links);
  return links[idx].getAttribute('data-value');
}

function allquCleanStepLabel(text) {
  return (text || '').trim().replace(/^\d+[A-Z]?\.\s*/, '');
}

function allquUpdateRouteHeader(pane) {
  if (!pane) return;
  var links = allquStepLinks(pane);
  if (!links.length) return;
  var idx = allquCurrentStepIndex(links);
  var label = allquCleanStepLabel(links[idx].textContent);
  pane.querySelectorAll('.suite-route-step').forEach(function (el) {
    el.textContent = 'Paso ' + (idx + 1);
  });
  pane.querySelectorAll('.suite-route-title').forEach(function (el) {
    el.textContent = label;
  });
}

function allquNotifyResize() {
  window.dispatchEvent(new Event('resize'));
  setTimeout(function () { window.dispatchEvent(new Event('resize')); }, 140);
}

function allquSyncRoutePanels(pane) {
  if (!pane) return;
  var value = allquCurrentRouteValue(pane);
  if (!value) return;
  pane.querySelectorAll('.suite-route-panel').forEach(function (panel) {
    var active = panel.getAttribute('data-suite-route-value') === value;
    panel.classList.toggle('suite-route-active', active);
    panel.hidden = !active;
    panel.setAttribute('aria-hidden', active ? 'false' : 'true');
    panel.style.setProperty('display', active ? 'block' : 'none', 'important');

    // v1.0.0: la navegación de la suite no usa nav_panel de Shiny.
    // Avisamos explícitamente a widgets/output bindings cuando una ruta
    // cambia de visibilidad para que tablas y gráficos recalculen tamaño.
    if (active) {
      panel.querySelectorAll('.shiny-bound-output').forEach(function (el) {
        try {
          if (window.jQuery) window.jQuery(el).trigger('shiny:visualchange');
        } catch (e) {}
      });
    }
  });
  window.dispatchEvent(new Event('resize'));
}

function allquSyncAllRoutes() {
  document.querySelectorAll('.suite-program-pane').forEach(allquSyncRoutePanels);
}

function allquUpdateGuidedNav(pane) {
  if (!pane) return;
  allquUpdateRouteHeader(pane);
}

function allquUpdateAllGuidedNav() {
  document.querySelectorAll('.suite-program-pane').forEach(function (pane) {
    allquUpdateGuidedNav(pane);
  });
}

function allquMoveStep(button, delta) {
  var pane = button.closest('.suite-program-pane');
  var links = allquStepLinks(pane);
  if (!links.length) return;
  var idx = allquCurrentStepIndex(links);
  var target = idx + delta;
  if (target < 0 || target >= links.length) return;
  links[target].click();
  setTimeout(function () {
    allquSyncRoutePanels(pane);
    allquUpdateGuidedNav(pane);
    allquNotifyResize();
    var main = pane.querySelector('.suite-module-main');
    if (main) main.scrollIntoView({behavior:'auto', block:'start'});
  }, 40);
}

document.addEventListener('click', function (ev) {
  var closeDrawerBtn = ev.target.closest('.cerrar-drawer');
  if (closeDrawerBtn) {
    ev.preventDefault();
    var drawer = closeDrawerBtn.closest('.drawer-config');
    if (drawer) window.closeDrawer(drawer.id);
    return;
  }

  var hatunRoute = ev.target.closest('.suite-program-pane[data-program="hatun"] button');
  if (hatunRoute && allquHatunRouteFallback(hatunRoute)) {
    // El observer Shiny puede ejecutar la misma selección; el fallback solo
    // garantiza respuesta visual inmediata.
  }

  var recorrido = ev.target.closest('.suite-global-recorrido');
  if (recorrido) {
    ev.preventDefault();
    ev.stopPropagation();
    var pane = allquActiveProgramPane();
    var layout = pane ? pane.querySelector('.suite-module-layout') : null;
    if (layout) {
      var willOpen = !layout.classList.contains('suite-sidebar-open');
      allquCloseSidebars(layout);
      layout.classList.toggle('suite-sidebar-open', willOpen);
      allquNotifyResize();
    }
    return;
  }

  if (ev.target.closest('.suite-open-project')) {
    ev.preventDefault();
    allquProjectDrawer(true);
    return;
  }
  if (ev.target.closest('.suite-close-project')) {
    ev.preventDefault();
    allquProjectDrawer(false);
    return;
  }

  var familyNav = ev.target.closest('.navbar-nav .nav-link');
  if (familyNav) {
    setTimeout(function () {
      allquUpdateActiveProgramStrip();
      allquCloseSidebars(null);
      window.scrollTo({top:0, left:0, behavior:'auto'});
      var activePane = allquActiveProgramPane();
      if (activePane) activePane.scrollTop = 0;
      allquNotifyResize();
      requestAnimationFrame(function(){ window.scrollTo(0,0); });
    }, 40);
  }

  var navLink = ev.target.closest('.suite-manual-sidebar .nav-link');
  if (navLink) {
    var pane = navLink.closest('.suite-program-pane');
    setTimeout(function () {
      allquSyncRoutePanels(pane);
      allquUpdateGuidedNav(pane);
      allquNotifyResize();
    }, 40);
  }
}, true);

document.addEventListener('keydown', function (ev) {
  if (ev.key === 'Escape') {
  allquProjectDrawer(false);
  document.querySelectorAll('.drawer-config.drawer-abierto').forEach(function(el){ window.closeDrawer(el.id); });
}
});

var allquNavObserver = new MutationObserver(function (mutations) {
  var panes = new Set();
  mutations.forEach(function (m) {
    if (m.type === 'attributes' && (m.attributeName === 'class' || m.attributeName === 'aria-selected')) {
      var pane = m.target.closest ? m.target.closest('.suite-program-pane') : null;
      if (pane) panes.add(pane);
    }
  });
  panes.forEach(function (pane) {
    allquSyncRoutePanels(pane);
    allquUpdateGuidedNav(pane);
  });
  allquUpdateActiveProgramStrip();
});

$(document).on('shiny:connected', function () {  // v1.2.0: evento jQuery de Shiny
  // v1.0.0: el servidor ya enviaba este mensaje al terminar de cargar
  // una base, pero no existía un handler en el navegador.
  if (window.Shiny && !window.__allquProjectDrawerHandlerRegistered) {
    Shiny.addCustomMessageHandler('allqu-suite-close-project-drawer', function (msg) {
      allquProjectDrawer(false);
    });
    Shiny.addCustomMessageHandler('allqu-suite-open-project-drawer', function (msg) {
      allquProjectDrawer(true);
    });
    window.__allquProjectDrawerHandlerRegistered = true;
  }

  document.querySelectorAll('.suite-program-pane').forEach(function (pane) {
    allquNavObserver.observe(pane, {subtree:true, attributes:true, attributeFilter:['class','aria-selected']});
  });
  document.querySelectorAll('.navbar-nav .nav-link').forEach(function (link) {
    allquNavObserver.observe(link, {attributes:true, attributeFilter:['class','aria-selected']});
  });
  allquSyncAllRoutes();
  allquUpdateAllGuidedNav();
  allquUpdateActiveProgramStrip();
});


if (window.Shiny) {
  Shiny.addCustomMessageHandler('allqu-suite-close-sidebars', function (msg) {
    allquCloseSidebars(null);
    setTimeout(function () {
      allquSyncAllRoutes();
      allquUpdateAllGuidedNav();
    }, 40);
  });

}


// v1.0.0 plot resize. recalcula gráficos al entrar en una pestaña.
document.addEventListener('shown.bs.tab', function(){
  window.dispatchEvent(new Event('resize'));
  if (window.Shiny && Shiny.setInputValue) {
    Shiny.setInputValue('suite_plot_resize', Date.now(), {priority:'event'});
  }
});


// Allqu Ayllu v1.0.0. Cada programa abre desde el inicio de su contenido.
(function(){
  function resetSuiteScroll(){
    requestAnimationFrame(function(){
      var scroller=document.scrollingElement || document.documentElement;
      if(scroller) scroller.scrollTop=0;
      window.scrollTo({top:0,left:0,behavior:'auto'});
    });
  }
  document.addEventListener('shown.bs.tab', function(ev){
    var link=ev.target;
    if(link && link.closest && link.closest('.navbar-nav')) resetSuiteScroll();
  });
  document.addEventListener('click', function(ev){
    var link=ev.target.closest && ev.target.closest('.navbar-nav .nav-link');
    if(link) setTimeout(resetSuiteScroll,50);
  }, true);
})();

// v1.0.0: Recorrido retirado. La navegación principal se realiza mediante pestañas.

// v1.0.0. Reset único de scroll para las tres barras fijas.
(function(){
  function resetAllquViewport(){
    var nodes=[document.scrollingElement,document.documentElement,document.body];
    document.querySelectorAll('.bslib-page-sidebar,.bslib-sidebar-layout>.main,.suite-program-pane,.suite-module-main').forEach(function(el){nodes.push(el);});
    nodes.forEach(function(el){try{if(el) el.scrollTop=0;}catch(e){}});
    try{window.scrollTo(0,0);}catch(e){}
  }
  document.addEventListener('shown.bs.tab',function(ev){
    var link=ev.target;
    if(link && link.closest && (link.closest('.navbar-nav') || link.closest('.suite-main-tabs'))){
      requestAnimationFrame(resetAllquViewport);
      setTimeout(resetAllquViewport,40);
    }
  });
  window.addEventListener('load',function(){setTimeout(resetAllquViewport,0);});
})();







// ==========================================================
// v1.0.0. ALLQUCHA: POSICIÓN INICIAL ÚNICA
// No usa scrollIntoView ni anclajes. Al ENTRAR a Allqucha
// coloca el documento en su inicio una sola vez.
// ==========================================================
(function(){
  function isAllquchaLink(link){
    if(!link) return false;
    var value=(link.getAttribute('data-value') || '').toLowerCase();
    var text=(link.textContent || '').trim();
    return value==='allqucha' || /Allqucha/i.test(text);
  }

  function resetDocumentTop(){
    requestAnimationFrame(function(){
      var root=document.scrollingElement || document.documentElement;
      if(root){ root.scrollTop=0; root.scrollLeft=0; }
      document.documentElement.scrollTop=0;
      if(document.body) document.body.scrollTop=0;
      window.scrollTo(0,0);
    });
  }

  document.addEventListener('shown.bs.tab',function(ev){
    var link=ev.target;
    if(link && link.closest && link.closest('.navbar-nav') && isAllquchaLink(link)){
      resetDocumentTop();
    }
  });

  document.addEventListener('click',function(ev){
    var link=ev.target && ev.target.closest ? ev.target.closest('.navbar-nav .nav-link') : null;
    if(isAllquchaLink(link)) setTimeout(resetDocumentTop,50);
  },true);

  $(document).on('shiny:connected',function(){
    var active=document.querySelector('.navbar-nav .nav-link.active');
    if(isAllquchaLink(active)) resetDocumentTop();
  });
})();


// ==========================================================
// v1.0.4: CASOS PASO A PASO - ESTADO SOLO DURANTE LA SESIÓN
// Conserva desplegables abiertos y posición vertical con sessionStorage.
// No se guarda dentro del proyecto .allqu ni entre sesiones del navegador.
// ==========================================================
window.AllquCases=(function(){
  var OPEN_KEY='allqu_cases_open_v104';
  var SCROLL_KEY='allqu_cases_scroll_v104';
  function root(){return document.getElementById('suite-cases-root');}
  function scroller(){
    var r=root(); if(!r) return null;
    return r.closest('.suite-program-pane') || document.scrollingElement || document.documentElement;
  }
  function cases(){
    var r=root();
    return r ? Array.from(r.querySelectorAll('details.suite-case')) : [];
  }
  function saveOpen(){
    var ids=cases().filter(function(d){return d.open;}).map(function(d){return d.id;});
    try{sessionStorage.setItem(OPEN_KEY,JSON.stringify(ids));}catch(e){}
  }
  function restoreOpen(){
    var r=root(); if(!r) return;
    var ids=[]; try{ids=JSON.parse(sessionStorage.getItem(OPEN_KEY)||'[]');}catch(e){}
    cases().forEach(function(d){d.open=ids.indexOf(d.id)>=0;});
  }
  function saveScroll(){
    var s=scroller(); if(!s) return;
    var y=(s===document.scrollingElement||s===document.documentElement)?window.scrollY:s.scrollTop;
    try{sessionStorage.setItem(SCROLL_KEY,String(y||0));}catch(e){}
  }
  function restoreScroll(){
    var s=scroller(); if(!s) return;
    var y=0; try{y=parseInt(sessionStorage.getItem(SCROLL_KEY)||'0',10)||0;}catch(e){}
    setTimeout(function(){
      if(s===document.scrollingElement||s===document.documentElement){window.scrollTo(0,y);} else {s.scrollTop=y;}
    },120);
  }
  document.addEventListener('toggle',function(ev){
    if(ev.target&&ev.target.matches&&ev.target.matches('#suite-cases-root details.suite-case')) saveOpen();
  },true);
  document.addEventListener('scroll',function(){if(root()) saveScroll();},true);
  document.addEventListener('shown.bs.tab',function(ev){
    var link=ev.target; if(!link)return;
    if((link.getAttribute('data-value')||'')==='casos'){restoreOpen();restoreScroll();}
  });
  $(document).on('shiny:connected',function(){restoreOpen();});
  return {restoreOpen:restoreOpen,restoreScroll:restoreScroll};
})();;


// ==========================================================
// v1.2.0: ENTRADA DESDE LA BIENVENIDA, BARRA DEL PROGRAMA
// Y TEXTOS DEL SELECTOR DE ARCHIVOS EN ESPAÑOL
// ==========================================================
(function(){
  var ENTRADAS = ['suite_aceptar_bienvenida','suite_abrir_tariq','suite_empezar_base','suite_empezar_proyecto'];

  function irArriba(){
    var nodes=[document.scrollingElement,document.documentElement,document.body];
    nodes.forEach(function(el){try{if(el) el.scrollTop=0;}catch(e){}});
    try{window.scrollTo(0,0);}catch(e){}
  }
  function irArribaVariasVeces(){
    // conditionalPanel muestra el espacio de trabajo un instante después
    // del clic; se repite para cubrir ese retraso.
    [0,60,200,450].forEach(function(t){ setTimeout(irArriba,t); });
  }

  // Los eventos de Shiny se emiten con jQuery: hay que escucharlos con jQuery.
  $(document).on('shiny:inputchanged', function(ev){
    if (ENTRADAS.indexOf(ev.name) >= 0 && ev.value) {
      document.body.classList.remove('suite-en-bienvenida');
      irArribaVariasVeces();
    }
    if (ev.name === 'suite_programa') {
      [40,200].forEach(function(t){ setTimeout(function(){
        if (typeof allquUpdateActiveProgramStrip === 'function') allquUpdateActiveProgramStrip();
      }, t); });
    }
  });
  document.addEventListener('shown.bs.tab', function(ev){
    var link=ev.target;
    if (link && link.closest && link.closest('.navbar-nav') && typeof allquUpdateActiveProgramStrip === 'function') {
      allquUpdateActiveProgramStrip();
    }
  });

  function registrarMensajes(){
    if (!window.Shiny || window.__allquV120Handlers) return;
    Shiny.addCustomMessageHandler('allqu-suite-focus-importador', function (msg) {
      setTimeout(function(){
        irArriba();
        var card = document.getElementById('allqucha-archivo');
        card = card ? card.closest('.card') : null;
        if (card) {
          card.classList.add('suite-destacar');
          setTimeout(function(){ card.classList.remove('suite-destacar'); }, 2600);
        }
      }, 300);
    });
    window.__allquV120Handlers = true;
  }
  $(document).on('shiny:connected', registrarMensajes);
  registrarMensajes();

  // Shiny escribe "Browse...", "No file selected" y "Upload complete" en
  // inglés. Se traducen en el navegador para todos los selectores de archivo.
  var TRAD = {
    'Browse...': 'Buscar archivo…',
    'No file selected': 'Ningún archivo seleccionado',
    'Upload complete': 'Archivo cargado',
    'Uploading...': 'Cargando…'
  };
  function traducirArchivos(root){
    (root || document).querySelectorAll('.btn-file, .progress-bar, .shiny-input-container input[type=text][readonly]').forEach(function(el){
      if (el.tagName === 'INPUT') {
        if (TRAD[el.placeholder]) el.placeholder = TRAD[el.placeholder];
        return;
      }
      el.childNodes.forEach(function(n){
        if (n.nodeType === 3) {
          var t = n.textContent.trim();
          if (TRAD[t]) n.textContent = n.textContent.replace(t, TRAD[t]);
        }
      });
    });
  }
  document.addEventListener('DOMContentLoaded', function(){
    traducirArchivos(document);
    var pendiente = false;
    new MutationObserver(function(){
      if (pendiente) return;
      pendiente = true;
      requestAnimationFrame(function(){ pendiente = false; traducirArchivos(document); });
    })
      .observe(document.body, {subtree:true, childList:true, characterData:true});
  });
})();
