/* offline.js - Busqueda local de respaldo para el chat de La Pala.
   Si la peticion al chat falla (sin internet o servidor caido), busca en el
   ultimo catalogo guardado por el service worker y responde igual.

   Configurar ANTES de cargar este archivo:
   <script>window.LP_OFFLINE_CONFIG = { chatUrl:'/chat', catalogoUrl:'/api/oportunidades', ... }</script>
   <script src="offline.js"></script>
*/
(function (root) {
  'use strict';
  const STOP = new Set(('de del la las el los un una unos unas y e o u a en con para por que se su sus al lo les hay mas menos ' +
    'quiero necesito busco buscar busca dame muestrame muestra dime algo sobre entre como cual cuales tienen tiene favor hola ver ' +
    'licitacion licitaciones oportunidad oportunidades convocatoria convocatorias proceso procesos contratacion contrataciones').split(' '));

  const SINONIMOS = [ // grupos basicos; ampliable via LP_OFFLINE_CONFIG.sinonimos
    ['construccion', 'obra', 'infraestructura', 'edificacion', 'refaccion', 'remodelacion'],
    ['carretera', 'camino', 'vial', 'puente', 'asfalto', 'pavimento'],
    ['salud', 'medicamento', 'hospital', 'farmacia', 'clinica', 'insumo', 'reactivo'],
    ['consultoria', 'asesoria', 'estudio', 'diseno', 'supervision', 'fiscalizacion'],
    ['tecnologia', 'software', 'informatica', 'computacion', 'hardware', 'computadora', 'servidor'],
    ['vehiculo', 'automotor', 'camioneta', 'movilidad', 'transporte'],
    ['alimento', 'alimentacion', 'vivere', 'comida', 'desayuno', 'refrigerio'],
    ['limpieza', 'aseo', 'mantenimiento', 'fumigacion'],
    ['seguridad', 'vigilancia', 'resguardo', 'custodia'],
    ['educacion', 'escuela', 'colegio', 'capacitacion', 'formacion', 'curso'],
    ['agua', 'saneamiento', 'alcantarillado', 'riego', 'tuberia', 'potable'],
    ['energia', 'electricidad', 'electrico', 'solar', 'luminaria', 'iluminacion'],
    ['uniforme', 'vestimenta', 'ropa', 'textil', 'calzado'],
    ['combustible', 'diesel', 'gasolina', 'lubricante']
  ];

  const norm = (s) => String(s == null ? '' : s).normalize('NFD').replace(/[\u0300-\u036f]/g, '')
    .toLowerCase().replace(/[^a-z0-9]+/g, ' ').trim();
  const stem = (w) => {
    if (w.length > 5 && w.endsWith('es')) w = w.slice(0, -2);
    if (w.length > 3 && w.endsWith('s') && !w.endsWith('ss')) w = w.slice(0, -1);
    return w;
  };
  const tokens = (s) => [...new Set(norm(s).split(' ').filter(t => t.length >= 2 && !STOP.has(t)).map(stem))];

  function lev(a, b, max) {
    if (Math.abs(a.length - b.length) > max) return max + 1;
    let prev = Array.from({ length: b.length + 1 }, (_, i) => i);
    for (let i = 1; i <= a.length; i++) {
      const cur = [i];
      for (let j = 1; j <= b.length; j++)
        cur[j] = Math.min(prev[j] + 1, cur[j - 1] + 1, prev[j - 1] + (a[i - 1] === b[j - 1] ? 0 : 1));
      prev = cur;
    }
    return prev[b.length];
  }

  // calidad de coincidencia de un token de la consulta contra una palabra del catalogo
  function calidad(tok, w, sinSet) {
    if (tok === w) return 1;
    if (!/^\d+$/.test(tok)) {
      if (tok.length >= 4 && w.startsWith(tok)) return 0.85;
      if (w.length >= 5 && tok.startsWith(w)) return 0.8;
      if (sinSet && sinSet.has(w)) return 0.75;
      if (tok.length >= 5 && lev(tok, w, tok.length >= 8 ? 2 : 1) <= (tok.length >= 8 ? 2 : 1)) return 0.6;
    }
    return 0;
  }

  function buscarLocal(consulta, catalogo, opts) {
    opts = opts || {};
    const campos = opts.campos || { titulo: 'titulo', entidad: 'entidad', region: 'region', rubro: 'rubro', descripcion: 'descripcion' };
    const pesos = { titulo: 3, rubro: 2, entidad: 1.5, region: 1.5, descripcion: 1 };
    const n = opts.n || 10;
    const grupos = (opts.sinonimos || SINONIMOS).map(g => g.map(t => stem(norm(t))));
    const fecha = (r) => Date.parse(r[campos.fecha || 'fecha']) || 0;
    const recientes = () => catalogo.slice().sort((a, b) => fecha(b) - fecha(a)).slice(0, n);
    const q = String(consulta || '').trim();
    if (!catalogo.length) return { nivel: 'vacio', resultados: [], mensaje: 'No hay datos guardados para consultar sin conexi\u00f3n.' };

    // region detectada a partir de los valores del propio catalogo
    let toks = tokens(q), regionFiltro = null;
    if (campos.region) {
      const regs = [...new Set(catalogo.map(r => norm(r[campos.region])).filter(x => x.length >= 3))].sort((a, b) => b.length - a.length);
      const qn = ' ' + norm(q) + ' ';
      for (const r of regs) if (qn.includes(' ' + r + ' ')) { regionFiltro = r; toks = tokens(qn.split(' ' + r + ' ').join(' ')); break; }
    }
    const okRegion = (r) => !regionFiltro || norm(r[campos.region]).includes(regionFiltro);

    const filas = catalogo.map(r => {
      const pal = {};
      for (const f in pesos) if (campos[f]) pal[f] = norm(r[campos[f]]).split(' ').filter(Boolean).map(stem);
      return { r, pal };
    });
    const puntuar = (fila) => {
      let total = 0, hit = 0;
      for (const t of toks) {
        const sin = new Set(grupos.filter(g => g.includes(t)).flat());
        let mejor = 0;
        for (const f in fila.pal) for (const w of fila.pal[f]) {
          const c = calidad(t, w, sin) * pesos[f]; if (c > mejor) mejor = c;
        }
        if (mejor > 0) hit++; total += mejor;
      }
      return { cob: toks.length ? hit / toks.length : 0, pun: toks.length ? total / (toks.length * 3) : 0 };
    };
    const pack = (items, nivel, extra) => ({ nivel, resultados: items.slice(0, n), ...extra });
    const msg = {
      exacta: (c) => `Encontr\u00e9 ${c} resultado(s) para \u00ab${q}\u00bb.`,
      parcial: () => `No hall\u00e9 coincidencias con todos los t\u00e9rminos de \u00ab${q}\u00bb; estos coinciden con parte de tu b\u00fasqueda.`,
      aproximada: () => `No hay coincidencias exactas para \u00ab${q}\u00bb; estos son los m\u00e1s cercanos.`,
      sin_filtro: () => 'No hay resultados en esa regi\u00f3n; te muestro lo m\u00e1s cercano sin ese filtro.',
      filtros: (c) => `Estas son las oportunidades que cumplen tu filtro (${c}).`,
      recientes: () => `No encontr\u00e9 nada relacionado con \u00ab${q}\u00bb. Te muestro las oportunidades m\u00e1s recientes.`
    };

    if (toks.length) {
      const sc = filas.map(f => ({ f, ...puntuar(f) }));
      const orden = (arr) => arr.sort((a, b) => b.pun - a.pun || fecha(b.f.r) - fecha(a.f.r)).map(x => x.f.r);
      for (const [nivel, cond] of [['exacta', c => c >= 0.999], ['parcial', c => c >= 0.5], ['aproximada', c => c > 0]]) {
        const hit = sc.filter(x => cond(x.cob) && okRegion(x.f.r));
        if (hit.length) return pack(orden(hit), nivel, { mensaje: msg[nivel](hit.length) });
      }
      if (regionFiltro) {
        const hit = sc.filter(x => x.cob > 0);
        if (hit.length) return pack(orden(hit), 'sin_filtro', { mensaje: msg.sin_filtro() });
      }
    } else if (regionFiltro) {
      const hit = catalogo.filter(okRegion);
      if (hit.length) return pack(hit.sort((a, b) => fecha(b) - fecha(a)), 'filtros', { mensaje: msg.filtros(hit.length) });
    }
    return pack(recientes(), 'recientes', { mensaje: msg.recientes() });
  }

  // ---- Integracion con el navegador (solo si hay window) -----------------
  if (typeof window !== 'undefined' && root.document) {
    const C = Object.assign({
      chatUrl: '/chat',
      chatTimeoutMs: 6000,   // si el servidor tarda mas (arranque en frio de Render), responde en local
      catalogoUrl: '/api/oportunidades',
      campos: null, sinonimos: null,
      // Como leer la consulta del body que envia tu frontend:
      leerConsulta: (b) => (b && (b.mensaje || b.message || b.consulta || b.query || b.texto || b.pregunta)) || '',
      // Como extraer el arreglo de oportunidades del JSON del catalogo:
      leerCatalogo: (j) => Array.isArray(j) ? j : (j.datos || j.data || j.items || j.oportunidades || []),
      // Forma de la respuesta: AJUSTALA a lo que espera tu frontend.
      armarRespuesta: (r) => ({ respuesta: r.mensaje + ' (modo sin conexi\u00f3n)', texto: r.mensaje + ' (modo sin conexi\u00f3n)', mensaje: r.mensaje,
        resultados: r.resultados, nivel: r.nivel, offline: true })
    }, root.LP_OFFLINE_CONFIG || {});

    if ('serviceWorker' in navigator) navigator.serviceWorker.register(C.swUrl || '/sw.js').catch(() => {});

    const banner = document.createElement('div');
    banner.textContent = 'Sin conexi\u00f3n \u2013 mostrando datos guardados';
    banner.style.cssText = 'position:fixed;left:0;right:0;top:0;z-index:99999;padding:6px 12px;text-align:center;font:14px sans-serif;background:#b45309;color:#fff;display:none';
    const actualizar = () => { banner.style.display = navigator.onLine ? 'none' : 'block'; };
    document.addEventListener('DOMContentLoaded', () => { document.body.appendChild(banner); actualizar(); });
    root.addEventListener('online', actualizar); root.addEventListener('offline', actualizar);

    const original = root.fetch.bind(root);
    async function respuestaLocal(init) {
      let cuerpo = {}; try { cuerpo = JSON.parse((init && init.body) || '{}'); } catch (_) {}
      const consulta = C.leerConsulta(cuerpo);
      let cat = [];
      try {
        const hit = await caches.match(C.catalogoUrl, { ignoreSearch: true });
        if (hit) cat = C.leerCatalogo(await hit.json());
      } catch (_) {}
      const r = buscarLocal(consulta, cat, { campos: C.campos || undefined, sinonimos: C.sinonimos || undefined });
      return new Response(JSON.stringify(C.armarRespuesta(r)), { status: 200, headers: { 'Content-Type': 'application/json' } });
    }
    root.fetch = async function (input, init) {
      const url = typeof input === 'string' ? input : input.url;
      const metodo = ((init && init.method) || (input && input.method) || 'GET').toUpperCase();
      if (metodo === 'POST' && url.indexOf(C.chatUrl) !== -1) {
        const ctl = new AbortController();
        const timer = setTimeout(() => ctl.abort(), C.chatTimeoutMs);
        try {
          const r = await original(input, Object.assign({}, init, { signal: ctl.signal }));
          clearTimeout(timer);
          if (r.ok) return r;
          throw new Error('http ' + r.status);
        } catch (_) { clearTimeout(timer); return respuestaLocal(init); }
      }
      return original(input, init);
    };
  }

  const api = { buscarLocal, norm, tokens };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else root.LPOffline = api;
})(typeof window !== 'undefined' ? window : globalThis);
