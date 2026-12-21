'use strict';
/* Visualizador Tomé (web). Todo corre en el navegador: los datos de familias se leen del Excel del propio
   dispositivo y se guardan SOLO en este navegador (localStorage). No se envía nada a ningún servidor. */

// ------------------------------------------------------------------ constantes
const GESTIONES = ['Trabajando', 'En evaluación', 'Debe salir', 'Derivar a otra unidad', 'Sin definir'];
const PAL_GESTION = {'Trabajando': '#1b9e77', 'En evaluación': '#e6ab02', 'Debe salir': '#d95f02', 'Derivar a otra unidad': '#7570b3', 'Sin definir': '#8d99ae'};
const PAL_HABIL = {'Hábil': '#1b9e77', 'No hábil': '#d95f02', 'Sin determinar': '#8d99ae', 'Sin familia registrada': '#ffffff'};
const PAL_DESTINO = {
  'Va a Zafarrancho (campamento)': '#1b9e77', 'Ingresa a Zafarrancho (regular)': '#0b6e4f', 'Hábil - no va / se queda': '#e6ab02',
  'No hábil - se queda': '#d95f02', 'Ya no vive en el campamento': '#b07aa1', 'No está en catastro': '#9c755f',
  'Por revisar (datos incompletos)': '#8d99ae', 'Quichiuto - hábil': '#2a9d8f', 'Quichiuto - salida autogestionada': '#e76f51', 'Quichiuto - fuera por decisión de la asamblea': '#7c5cbf',
  'Quichiuto - sitio sin hogar': '#bab0ac', 'Zafarrancho - sitio sin hogar': '#bab0ac', 'No tiene proyecto asociado': '#cccccc', 'Cupo reservado en Zafarrancho (en otro proyecto)': '#5b8def', 'Proyecto CNT': '#8e6bbf', 'Proyecto DS19': '#c77d3a', 'AVC': '#3d8fb0'};
const PAL_PROY = {'Zafarrancho': '#4e79a7', 'Quichiuto': '#2a9d8f'};
const PAL_CAMPS = ['#4e79a7', '#f28e2b', '#59a14f', '#b07aa1', '#e15759', '#76b7b2', '#edc948', '#9c755f', '#ff9da7', '#86bc86', '#bab0ac', '#1f77b4', '#d37295'];
const ORDEN_ETAPAS = ['Regular', 'No está en catastro', 'Ya no vive', 'Vive - no hábil', 'Hábil - sin subsidio', 'Hábil - subsidio sin aplicar', 'Hábil - subsidio aplicado', 'Datos incompletos'];
const SIN_HOGAR = ['Vivienda', 'Vivienda deshabitada'];
const LS_KEY = 'tome_datos_v1';
// Programas a los que puede estar vinculada una persona (además de Zafarrancho y Quichiuto)
const OTROS = {CNT: 'Proyecto CNT', DS19: 'Proyecto DS19', AVC: 'AVC'};
const SIN_PROY = 'No tiene proyecto asociado';
const OPC_PROY = [['Zafarrancho', 'Zafarrancho'], ['Quichiuto', 'Quichiuto'], ['CNT', OTROS.CNT], ['DS19', OTROS.DS19], ['AVC', OTROS.AVC], ['Sin proyecto', SIN_PROY]];

const $ = (s, r = document) => r.querySelector(s);
const $$ = (s, r = document) => [...r.querySelectorAll(s)];
const esc = s => String(s ?? '').replace(/[&<>"']/g, c => ({'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'}[c]));
const num = n => (n == null || n === '' || isNaN(n)) ? '—' : Number(n).toLocaleString('es-CL');
const norm = s => String(s ?? '').toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, '');
const tx = v => { if (v == null) return null; const t = String(v).trim(); return (t === '' || t === 'NA') ? null : t; };
const sn = v => { if (v == null) return null; const t = norm(String(v).trim()); return t === 'si' ? 'Sí' : t === 'no' ? 'No' : null; };
const dot = c => `<i style="background:${c}"></i>`;

// ------------------------------------------------------------------ estado
const BASE = {camps: [], cnc: [], sitios: []};
let DB = null;            // {familias, campamentos, params, archivo, fecha}
let FAM = [];             // familias enriquecidas
let CAMPS = [];           // campamentos enriquecidos
let MAPS = [];            // mapas Leaflet vivos
let ROL = null;                       // 'admin' (equipo SERVIU) | 'dir' (dirigenta, vista restringida)
const esDir = () => ROL === 'dir';
const esVis = () => ROL === 'vis';
const soloLec = () => ROL === 'dir' || ROL === 'vis';
const S = {v: 'camp', campTab: 'lista', gest: 'all', proyTab: 'zaf', fam: {q: '', proy: '', camp: '', dest: '', cond: '', n: 40}};

// ------------------------------------------------------------------ reglas (portadas de la app R)
function calcNodo(f) {
  const g = f.En_Catastro, h = f.Vive_Actualmente, i = f.Habil, j = f.Subsidio, k = f.Aplicado, l = f.Va_Al_Proyecto, tipo = f.Tipo_Sitio;
  let z;
  if (f.Origen === 'Regular') z = 'Regular - Ingresa al Proyecto';
  else if (g === 'No') z = l === 'Sí' ? 'Campamento - No en Catastro - Va al Proyecto' : 'Campamento - No en Catastro';
  else if (g === 'Sí' && h === 'No') z = l === 'Sí' ? 'Campamento - Catastro - Ya no vive - Va al Proyecto' : 'Campamento - Catastro - Ya no vive';
  else if (g === 'Sí' && h === 'Sí' && i === 'No') z = l === 'Sí' ? 'Campamento - Vive - No Hábil - Va al Proyecto' : 'Campamento - Vive - No Hábil';
  else if (g === 'Sí' && h === 'Sí' && i === 'Sí' && j === 'No' && l === 'No') z = 'Hábil - Sin Subsidio - Se queda en Campamento';
  else if (g === 'Sí' && h === 'Sí' && i === 'Sí' && j === 'No' && l === 'Sí') z = 'Hábil - Sin Subsidio - Va al Proyecto';
  else if (g === 'Sí' && h === 'Sí' && i === 'Sí' && j === 'Sí' && k === 'Sí') z = 'Hábil - Con Subsidio - Aplicado - Va al Proyecto';
  else if (g === 'Sí' && h === 'Sí' && i === 'Sí' && j === 'Sí' && k === 'No' && l === 'Sí') z = 'Hábil - Con Subsidio - No Aplicado - Va al Proyecto';
  else if (g === 'Sí' && h === 'Sí' && i === 'Sí' && j === 'Sí' && k === 'No' && l === 'No') z = 'Hábil - Con Subsidio - No Aplicado - No Va al Proyecto';
  else z = 'Revisar';
  const noHogar = tipo && !SIN_HOGAR.includes(tipo);
  if (f.Proyecto === 'Zafarrancho') return noHogar ? 'Sitio sin hogar - ' + tipo : z;
  if (f.Proyecto === 'Quichiuto') return noHogar ? 'Quichiuto - ' + tipo : (i === 'Sí' ? 'Quichiuto - Hábil' : i === 'No' ? 'Quichiuto - No Hábil' : 'Quichiuto - Sin determinar');
  return i === 'Sí' ? 'Sin proyecto - Hábil' : i === 'No' ? 'Sin proyecto - No Hábil' : 'Sin proyecto - Sin determinar';
}
function calcDestino(nodo, proy, hogar) {
  if (proy === 'Quichiuto' && !hogar) return 'Quichiuto - sitio sin hogar';
  if (proy === 'Zafarrancho' && !hogar) return 'Zafarrancho - sitio sin hogar';
  if (proy === 'Quichiuto') return /No Hábil/.test(nodo) ? 'Quichiuto - salida autogestionada' : /Hábil/.test(nodo) ? 'Quichiuto - hábil' : 'Por revisar (datos incompletos)';
  if (proy === 'Zafarrancho') {
    if (/^Regular/.test(nodo)) return 'Ingresa a Zafarrancho (regular)';
    if (/Va al Proyecto/.test(nodo)) return 'Va a Zafarrancho (campamento)';
    if (/Revisar/.test(nodo)) return 'Por revisar (datos incompletos)';
    if (/Ya no vive/.test(nodo)) return 'Ya no vive en el campamento';
    if (/No en Catastro/.test(nodo)) return 'No está en catastro';
    if (/No Hábil/.test(nodo)) return 'No hábil - se queda';
    return 'Hábil - no va / se queda';
  }
  if (OTROS[proy]) return OTROS[proy];
  return 'No tiene proyecto asociado';
}
function etapa(nodo) {
  if (/^Regular/.test(nodo)) return 'Regular';
  if (/No en Catastro/.test(nodo)) return 'No está en catastro';
  if (/Ya no vive/.test(nodo)) return 'Ya no vive';
  if (/No Hábil/.test(nodo)) return 'Vive - no hábil';
  if (/Sin Subsidio/.test(nodo)) return 'Hábil - sin subsidio';
  if (/Aplicado - Va/.test(nodo)) return 'Hábil - subsidio aplicado';
  if (/No Aplicado/.test(nodo)) return 'Hábil - subsidio sin aplicar';
  return 'Datos incompletos';
}
function catOcup(f) {
  if (f.Tipo_Sitio && !SIN_HOGAR.includes(f.Tipo_Sitio)) return 'Sede / bodega / taller';
  const txt = norm([f.Ocupacion_Principal, f.Ocupacion_Secundaria, f.Observaciones].filter(Boolean).join(' '));
  const pr = norm(f.Ocupacion_Principal || '');
  if (/pensionad|jubilad/.test(txt) && !/pescador|trabajador del mar|pescadora/.test(pr)) return 'Pensionado/a';
  if (/pescador|pescadora|trabajador del mar|mariscad|buzo|\bmar\b|lancha|embarcacion|algas|recolector/.test(txt)) return 'Trabaja del mar';
  if (!f.Ocupacion_Principal && !f.Ocupacion_Secundaria && !f.Observaciones) return 'Sin información';
  return 'No trabaja en el mar';
}
function fmtRun(r) {
  if (!r || /^X+/i.test(String(r))) return null;
  const t = String(r).replace(/[^0-9kK]/g, '').toUpperCase();
  if (t.length < 2) return null;
  return t.slice(0, -1).replace(/\B(?=(\d{3})+(?!\d))/g, '.') + '-' + t.slice(-1);
}
function edad(v) {
  if (!v) return null; const d = new Date(v); if (isNaN(d)) return null;
  const hoy = new Date(); let e = hoy.getFullYear() - d.getFullYear();
  if (hoy < new Date(hoy.getFullYear(), d.getMonth(), d.getDate())) e--;
  return (e >= 0 && e < 110) ? e : null;
}

// ------------------------------------------------------------------ datos
function normFam(r) {
  const f = {};
  for (const k in r) f[k] = (r[k] instanceof Date) ? r[k].toISOString().slice(0, 10) : (typeof r[k] === 'number' ? r[k] : tx(r[k]));
  ['En_Catastro', 'Vive_Actualmente', 'Habil', 'Subsidio', 'Aplicado', 'Va_Al_Proyecto'].forEach(k => f[k] = sn(f[k]));
  f.ID_Jefe_Hogar = String(f.ID_Jefe_Hogar);
  return f;
}
function enrich(f) {
  f.es_hogar = !f.Tipo_Sitio || SIN_HOGAR.includes(f.Tipo_Sitio);
  f.condicion = f.Habil === 'Sí' ? 'Hábil' : f.Habil === 'No' ? 'No hábil' : 'Sin determinar';
  f.Proyecto = f.Proyecto || 'Sin proyecto';
  // Etiqueta de proyecto de la persona: si no tiene proyecto, o respondió que NO va al proyecto, no se muestra Zafarrancho/Quichiuto.
  // (El embudo y los totales del proyecto siguen usando f.Proyecto para saber de qué lista viene.)
  f.otro = !!OTROS[f.Proyecto];                              // vinculado a CNT / DS19 / AVC
  const legado = OTROS[f.Motivo_Sin_Proyecto] ? f.Motivo_Sin_Proyecto : null;   // dato guardado con la versión anterior
  // Quichiuto: hábil pero que NO ingresa por decisión de la asamblea (Va al proyecto = No)
  f.excluido = (f.Proyecto === 'Quichiuto' || (f.Proyecto === 'Sin proyecto' && f.Campamento === 'Caleta Quichiuto')) && f.es_hogar && f.Habil === 'Sí' && f.Va_Al_Proyecto === 'No';
  if (f.excluido) f.Proyecto = 'Quichiuto';   // sigue en la lista de Quichiuto: sale por la vía autogestionada
  f.sinProy = !f.otro && !f.excluido && (f.Proyecto === 'Sin proyecto' || f.Va_Al_Proyecto === 'No');
  f.proyLabel = f.otro ? OTROS[f.Proyecto] : f.sinProy ? (legado ? OTROS[legado] : SIN_PROY) : f.Proyecto;
  f.motivoSin = null;
  f.nodo = calcNodo(f);
  f.conflicto = false;
  f.cupo = f.Proyecto === 'Zafarrancho' && /Va al Proyecto|Ingresa al Proyecto/.test(f.nodo) && f.es_hogar;
  f.destino = calcDestino(f.nodo, f.Proyecto, f.es_hogar);
  // Vinculada a otro proyecto (CNT/DS19/AVC) pero hábil, en catastro, viviendo y sin subsidio aplicado: siempre tiene un cupo reservado en Zafarrancho
  f.reserva = f.otro && f.es_hogar && f.En_Catastro === 'Sí' && f.Vive_Actualmente === 'Sí' && f.Habil === 'Sí' && f.Aplicado !== 'Sí';
  if (f.reserva) f.destino = 'Cupo reservado en Zafarrancho (en otro proyecto)';
  if (f.excluido) f.destino = 'Quichiuto - salida autogestionada';
  f.conflicto = f.Va_Al_Proyecto === 'No' && f.cupo;   // dice que NO va, pero por subsidio aplicado / ingreso regular el cálculo le da cupo
  f.ocup = catOcup(f);
  f.campf = f.Campamento || 'Regulares (sin campamento)';
  f.runf = fmtRun(f.RUN);
  f.edad = edad(f.Fecha_Nacimiento);
  f.q = norm([f.Nombre, f.ID_Jefe_Hogar, f.Campamento, f.Sitio, f.Observaciones].join(' ')) + ' ' + String(f.RUN || '').replace(/[^0-9kK]/g, '').toLowerCase();
  return f;
}
function param(k, def) { const v = DB && DB.params ? DB.params[k] : null; const n = Number(v); return (v != null && v !== '' && !isNaN(n)) ? n : def; }
function paramTxt(k, def) { const v = DB && DB.params ? DB.params[k] : null; return v ? String(v) : def; }

function construir() {
  FAM = DB ? DB.familias.map(f => enrich({...f})) : [];
  const over = new Map(((DB && DB.campamentos) || []).map(c => [c.Campamento, c]));
  CAMPS = BASE.camps.map(b => ({...b, ...cleanCamp(over.get(b.Campamento))}));
  CAMPS.forEach(c => c.cnc = BASE.cnc.find(p => String(p.Folio) === String(c.Folio)) || null);
  // campamentos que están solo en el Excel (nuevos): se agregan sin polígono
  for (const [n, o] of over) if (!CAMPS.find(c => c.Campamento === n) && tx(o.Comuna) !== 'Penco') CAMPS.push({Campamento: n, ...cleanCamp(o), cnc: null});
  const estrDe = {Zafarrancho: paramTxt('Estrategia_Zafarrancho', 'RELOCALIZACIÓN'), Quichiuto: paramTxt('Estrategia_Quichiuto', 'RELOCALIZACIÓN')};
  for (const c of CAMPS) {
    const fs = FAM.filter(f => f.Campamento === c.Campamento);
    const hog = fs.filter(f => f.es_hogar);
    c.hogares = hog.length; c.habiles = hog.filter(f => f.Habil === 'Sí').length; c.nohabiles = hog.filter(f => f.Habil === 'No').length;
    c.cupos = fs.filter(f => f.cupo).length;
    c.Gestion = GESTIONES.includes(c.Gestion) ? c.Gestion : 'Sin definir';
    c.vigente = c.Estrategia_Propia || c.Estrategia_CNC || null;
    const usar = String(c.Usar_CNC || '').toUpperCase() !== 'NO';
    const ep = c.Estrategia_Propia || (c.Proyecto ? estrDe[c.Proyecto] : null);
    const ec = String(c.Estrategia_CNC || '').toUpperCase();
    c.alineacion = !c.Proyecto ? 'Sin proyecto vinculado' : !usar ? 'No se compara (se ignora el CNC)' : !ep ? 'Estrategia del proyecto sin definir' : !c.Estrategia_CNC ? 'Sin estrategia en CNC'
      : ((/RELOC/.test(ep.toUpperCase()) && /RELOC/.test(ec)) || (/RAD/.test(ep.toUpperCase()) && /RAD/.test(ec))) ? 'Alineada con CNC' : 'Distinta a la del CNC ⚠';
    c.estrProy = ep;
  }
}
function cleanCamp(o) {
  if (!o) return {};
  const r = {};
  for (const k in o) { const v = o[k]; r[k] = typeof v === 'number' ? v : tx(v); }
  if (r.Folio != null) r.Folio = String(r.Folio);
  return r;
}
const lsKey = () => esDir() ? 'tome_dir_datos' : LS_KEY;
function guardarLocal() { if (esVis()) return true; try { localStorage.setItem(lsKey(), JSON.stringify(DB)); return true; } catch (e) { return false; } }
function cargarLocal() { try { const t = localStorage.getItem(lsKey()); return t ? JSON.parse(t) : null; } catch (e) { return null; } }

async function leerExcel(file) {
  const buf = await file.arrayBuffer();
  const wb = XLSX.read(buf, {type: 'array', cellDates: true});
  const faltan = ['Familias', 'Campamentos'].filter(n => !wb.Sheets[n]);
  if (faltan.length) throw new Error('El archivo no tiene la(s) hoja(s): ' + faltan.join(', ') + '. Usa el Base_Datos_Tome.xlsx.');
  const rows = n => XLSX.utils.sheet_to_json(wb.Sheets[n], {defval: null, raw: true});
  const familias = rows('Familias').filter(r => r.ID_Jefe_Hogar != null).map(normFam);
  const campamentos = rows('Campamentos').filter(r => r.Campamento);
  const params = {};
  if (wb.Sheets.Parametros) XLSX.utils.sheet_to_json(wb.Sheets.Parametros, {header: 1, defval: null}).forEach(r => { if (r[0] && r[1] != null) params[String(r[0]).trim()] = r[1]; });
  return {familias, campamentos, params, archivo: file.name, fecha: new Date().toISOString()};
}


// ------------------------------------------------------------------ sincronización cifrada (GitHub)
// El Excel (ya leído) se cifra en el navegador con AES-256-GCM (clave derivada con PBKDF2) y se guarda en datos/base.enc.
// Sin la clave el archivo es ilegible aunque el repositorio sea público. La clave y el token nunca se envían a ningún otro lugar.
const REPO = 'chlorenzof/visualizador-tome', RUTA = 'datos/base.enc', RAW = `https://raw.githubusercontent.com/${REPO}/main/${RUTA}`;
const K_TOK = 'tome_gh', K_PW = 'tome_clave';
const ls = (k, v) => { try { if (v === undefined) return localStorage.getItem(k); if (v === null) localStorage.removeItem(k); else localStorage.setItem(k, v); } catch (e) {} return null; };
const b64 = u8 => { let s = ''; for (let i = 0; i < u8.length; i += 0x8000) s += String.fromCharCode.apply(null, u8.subarray(i, i + 0x8000)); return btoa(s); };
const unb64 = t => Uint8Array.from(atob(t), c => c.charCodeAt(0));
async function derivar(pw, salt) {
  const km = await crypto.subtle.importKey('raw', new TextEncoder().encode(pw), 'PBKDF2', false, ['deriveKey']);
  return crypto.subtle.deriveKey({name: 'PBKDF2', salt, iterations: 250000, hash: 'SHA-256'}, km, {name: 'AES-GCM', length: 256}, false, ['encrypt', 'decrypt']);
}
async function cifrar(obj, pw) {
  const salt = crypto.getRandomValues(new Uint8Array(16)), iv = crypto.getRandomValues(new Uint8Array(12));
  const ct = await crypto.subtle.encrypt({name: 'AES-GCM', iv}, await derivar(pw, salt), new TextEncoder().encode(JSON.stringify(obj)));
  return {v: 1, upd: new Date().toISOString(), salt: b64(salt), iv: b64(iv), data: b64(new Uint8Array(ct))};
}
async function descifrar(env, pw) {
  try {
    const pt = await crypto.subtle.decrypt({name: 'AES-GCM', iv: unb64(env.iv)}, await derivar(pw, unb64(env.salt)), unb64(env.data));
    return JSON.parse(new TextDecoder().decode(pt));
  } catch (e) { throw new Error('Clave incorrecta'); }
}
function dlg(titulo, texto, campos, ok) {
  return new Promise(res => {
    const d = document.createElement('div'); d.className = 'dlg';
    d.innerHTML = `<form class="dlgbox"><h3>${esc(titulo)}</h3><p class="note">${texto}</p>${campos.map(c => c.type === 'checkbox'
      ? `<label class="chk"><input type="checkbox" id="d_${c.id}" ${c.value ? 'checked' : ''}> ${esc(c.label)}</label>`
      : c.type === 'area' ? `<label>${esc(c.label)}<textarea id="d_${c.id}" rows="4">${esc(c.value || '')}</textarea></label>`
      : `<label>${esc(c.label)}<input id="d_${c.id}" type="${c.type || 'text'}" value="${esc(c.value || '')}" autocomplete="off"></label>`).join('')}
      <div class="row" style="margin-top:12px"><button class="btn" type="submit">${esc(ok)}</button><button class="btn sec" type="button" id="d_x">Cancelar</button></div></form>`;
    document.body.appendChild(d);
    const fin = v => { d.remove(); res(v); };
    $('#d_x', d).onclick = () => fin(null);
    $('form', d).onsubmit = e => { e.preventDefault(); const o = {}; campos.forEach(c => { const el = $('#d_' + c.id, d); o[c.id] = c.type === 'checkbox' ? el.checked : el.value.trim(); }); fin(o); };
    setTimeout(() => { const f = $('input, textarea', d); if (f) f.focus(); }, 50);
  });
}
async function sincronizar() {
  if (esDir()) return 'ok';
  let env;
  try { const r = await fetch(RAW + '?t=' + Date.now(), {cache: 'no-store'}); if (!r.ok) return 'sin'; env = await r.json(); } catch (e) { return 'offline'; }
  if (DB && DB.rev === env.upd) return 'ok';
  let pw = ls(K_PW), recordar = !!pw;
  if (!pw) {
    const r = await dlg('Datos actualizados', 'Hay una base de datos más reciente. Ingresa la <b>clave de los datos</b> para descifrarla en este dispositivo.',
      [{id: 'pw', label: 'Clave de los datos', type: 'password'}, {id: 'rec', label: 'Recordar la clave en este dispositivo', type: 'checkbox', value: true}], 'Abrir');
    if (!r || !r.pw) return 'cancel';
    pw = r.pw; recordar = r.rec;
  }
  try {
    const d = await descifrar(env, pw); d.rev = env.upd; PEND.forEach(e => aplicarEdicion(d, e)); DB = d; construir(); guardarLocal();
    if (recordar) ls(K_PW, pw);
    return 'nuevo';
  } catch (e) { ls(K_PW, null); alert('La clave es incorrecta. Inténtalo de nuevo (Datos → Buscar actualizaciones).'); return 'error'; }
}
async function publicar() {
  if (!DB) { alert('Primero carga el Excel.'); return false; }
  const hay = !!ls(K_PW);
  const campos = [{id: 'pw', label: 'Clave de los datos (mínimo 10 caracteres)', type: 'password', value: ls(K_PW) || ''}];
  if (!hay) campos.push({id: 'pw2', label: 'Repite la clave', type: 'password'});
  campos.push({id: 'tok', label: 'Token de GitHub', type: 'password', value: ls(K_TOK) || ''}, {id: 'rec', label: 'Recordar clave y token en este dispositivo', type: 'checkbox', value: true});
  const r = await dlg('Subir cifrado a GitHub', 'Los datos se cifran aquí, en tu dispositivo, antes de subirse. <b>Guarda bien la clave: si la pierdes, no se pueden recuperar.</b>', campos, 'Cifrar y subir');
  if (!r) return false;
  if (r.pw.length < 10) { alert('La clave debe tener al menos 10 caracteres. Usa una frase fácil de recordar.'); return false; }
  if (!hay && r.pw !== r.pw2) { alert('Las claves no coinciden.'); return false; }
  if (!r.tok) { alert('Falta el token de GitHub (ver instrucciones en Datos).'); return false; }
  const H = {Authorization: 'Bearer ' + r.tok, Accept: 'application/vnd.github+json'}, api = `https://api.github.com/repos/${REPO}/contents/${RUTA}`;
  try {
    DB.fecha = DB.fecha || new Date().toISOString();
    const env = await cifrar(DB, r.pw);
    let sha; const g = await fetch(api + '?ref=main&t=' + Date.now(), {headers: H});
    if (g.status === 200) sha = (await g.json()).sha; else if (g.status !== 404) throw new Error(g.status === 401 || g.status === 403 ? 'El token no es válido o no tiene permiso (Contents: lectura y escritura).' : 'GitHub respondió ' + g.status);
    const p = await fetch(api, {method: 'PUT', headers: {...H, 'Content-Type': 'application/json'},
      body: JSON.stringify({message: 'Actualizar datos cifrados', content: btoa(JSON.stringify(env)), branch: 'main', ...(sha ? {sha} : {})})});
    if (!p.ok) throw new Error(p.status === 401 || p.status === 403 || p.status === 404 ? 'El token no tiene permiso para escribir en el repositorio.' : 'GitHub respondió ' + p.status);
    DB.rev = env.upd; PEND = []; guardarPend(); guardarLocal(); if (typeof postSubida === 'function') postSubida();
    if (r.rec) { ls(K_TOK, r.tok); ls(K_PW, r.pw); }
    alert('Listo. Los datos se subieron cifrados. Tus otros dispositivos los verán al abrir la app (puede tardar unos minutos).');
    return true;
  } catch (e) { alert('No se pudo subir.\n' + e.message); return false; }
}


// ------------------------------------------------------------------ edición
// Cada edición se aplica en el dispositivo y queda en una lista de "pendientes". Al subir, se vuelve a aplicar sobre la
// versión más reciente de GitHub (así no se pisan cambios hechos desde otro dispositivo en otros registros).
const K_PEND = 'tome_pend';
let PEND = []; try { PEND = JSON.parse(ls(K_PEND) || '[]'); } catch (e) { PEND = []; }
const guardarPend = () => ls(K_PEND, PEND.length ? JSON.stringify(PEND) : null);
const SN = ['', 'Sí', 'No'];
const specFam = () => [
  {k: 'Nombre', l: 'Nombre'}, {k: 'RUN', l: 'RUN'}, {k: 'Telefono_1', l: 'Teléfono 1', t: 'tel'}, {k: 'Telefono_2', l: 'Teléfono 2', t: 'tel'},
  {k: 'Campamento', l: 'Campamento', o: ['', ...[...new Set(CAMPS.map(c => c.Campamento))]]}, {k: 'Sitio', l: 'Sitio'},
  {k: 'Proyecto', l: 'Proyecto al que está vinculada', o: OPC_PROY}, {k: 'Tipo_Sitio', l: 'Tipo de sitio', o: ['', ...new Set(FAM.map(f => f.Tipo_Sitio).filter(Boolean))]},
  {k: 'En_Catastro', l: 'En catastro', o: SN}, {k: 'Vive_Actualmente', l: 'Vive actualmente', o: SN}, {k: 'Habil', l: 'Hábil', o: SN},
  {k: 'Subsidio', l: 'Con subsidio', o: SN}, {k: 'Aplicado', l: 'Subsidio aplicado', o: SN}, {k: 'Va_Al_Proyecto', l: '¿Va al proyecto?', o: SN},
  {k: 'Motivo_No_Habil', l: 'Motivo (si no es hábil)'}, {k: 'Integrantes_Hogar', l: 'Integrantes del hogar', t: 'num'},
  {k: 'Ocupacion_Principal', l: 'Ocupación principal'}, {k: 'Ocupacion_Secundaria', l: 'Ocupación secundaria'}, {k: 'Observaciones', l: 'Observaciones', t: 'area'}, {k: 'Alertas', l: 'Alertas', t: 'area'}];
const SPEC_CAMP = [
  {k: 'Gestion', l: 'Decisión de gestión', o: GESTIONES}, {k: 'Motivo_Gestion', l: 'Por qué', t: 'area'}, {k: 'Unidad_Destino', l: 'Unidad a la que se deriva'},
  {k: 'Responsable', l: 'Responsable'}, {k: 'Prioridad', l: 'Prioridad', o: ['', 'alta', 'media', 'baja']}, {k: 'Proxima_Accion', l: 'Próxima acción'}, {k: 'Fecha_Proxima_Accion', l: 'Fecha próxima acción', t: 'date'},
  {k: 'Proyecto', l: 'Proyecto', o: ['', 'Zafarrancho', 'Quichiuto']}, {k: 'Situacion', l: 'Situación (ej. Desalojado)'},
  {k: 'Propiedad', l: 'Tipo de propiedad'}, {k: 'Propietario', l: 'Propietario(s)', t: 'area'}, {k: 'Rol_Predio', l: 'Rol de avalúo'}, {k: 'Fuente_Datos', l: 'Fuente del dato'},
  {k: 'Hogares_Catastro', l: 'Hogares catastro', t: 'num'}, {k: 'Hogares_Censo', l: 'Hogares censo', t: 'num'}, {k: 'Superficie_ha', l: 'Superficie (ha)', t: 'num'},
  {k: 'Estrategia_Propia', l: 'Estrategia propia', o: ['', 'RELOCALIZACIÓN', 'RADICACIÓN']}, {k: 'Usar_CNC', l: '¿Considerar estrategia del CNC?', o: ['', 'Sí', 'No']}, {k: 'Observaciones', l: 'Observaciones', t: 'area'}];
function aplicarEdicion(db, e) {
  if (e.t === 'fam') { const f = db.familias.find(x => String(x.ID_Jefe_Hogar) === String(e.id)); if (f) Object.assign(f, e.c); else if (e.nuevo) db.familias.push({ID_Jefe_Hogar: e.id, ...e.c}); }
  else { let c = db.campamentos.find(x => x.Campamento === e.id); if (!c) { c = {Campamento: e.id}; db.campamentos.push(c); } Object.assign(c, e.c); }
}
function toast(m) { const d = document.createElement('div'); d.className = 'toast'; d.textContent = m; document.body.appendChild(d); setTimeout(() => d.remove(), 3500); }
function formEditar(t, id) {
  const src = t === 'fam' ? DB.familias.find(x => x.ID_Jefe_Hogar === id) : (DB.campamentos.find(x => x.Campamento === id) || {Campamento: id});
  if (!src) return;
  const spec = t === 'fam' ? specFam() : SPEC_CAMP;
  const campo = c => {
    let v = src[c.k] == null ? '' : src[c.k];
    if (c.k === 'Proyecto' && v === '') v = 'Sin proyecto';
    if (c.o) { const o = c.o.map(x => Array.isArray(x) ? x : [x, x === '' ? '—' : x]); if (v !== '' && !o.some(x => x[0] === v)) o.push([v, v]);
      return `<label>${esc(c.l)}<select name="${c.k}">${o.map(x => `<option value="${esc(x[0])}" ${x[0] === v ? 'selected' : ''}>${esc(x[1])}</option>`).join('')}</select></label>`; }
    if (c.t === 'area') return `<label>${esc(c.l)}<textarea name="${c.k}" rows="3">${esc(v)}</textarea></label>`;
    const ty = c.t === 'num' ? 'number" step="any" inputmode="decimal' : c.t === 'date' ? 'date' : c.t === 'tel' ? 'tel' : 'text';
    return `<label>${esc(c.l)}<input name="${c.k}" type="${ty}" value="${esc(c.t === 'date' ? String(v).slice(0, 10) : v)}"></label>`;
  };
  openSheet(`<h2>✏️ Editar ${t === 'fam' ? esc(src.Nombre || 'registro') : esc(id)}</h2>
    <form id="fedit" data-t="${t}" data-id="${esc(id)}" class="fedit">${spec.map(campo).join('')}
    <div class="row" style="margin:14px 0 30px"><button class="btn" type="submit">💾 Guardar</button><button class="btn sec" type="button" data-act="canceledit" data-t="${t}" data-id="${esc(id)}">Cancelar</button></div></form>
    <p class="note">Los cambios se guardan en este dispositivo y se suben cifrados para los demás.</p>`);
}
async function guardarEdicion(form) {
  const t = form.dataset.t, id = form.dataset.id, src = t === 'fam' ? DB.familias.find(x => x.ID_Jefe_Hogar === id) : (DB.campamentos.find(x => x.Campamento === id) || {});
  const spec = t === 'fam' ? specFam() : SPEC_CAMP, c = {};
  spec.forEach(f => {
    let v = form.elements[f.k].value.trim(); v = v === '' ? null : (f.t === 'num' ? Number(v.replace(',', '.')) : v);
    if (f.t === 'num' && v != null && isNaN(v)) v = null;
    const old = src[f.k] == null ? null : src[f.k];
    if (String(v) !== String(old) && !(f.t === 'date' && old && String(old).slice(0, 10) === v)) c[f.k] = v;
  });
  if (!Object.keys(c).length) { toast('Sin cambios'); return t === 'fam' ? openFam(id) : openCamp(id); }
  const e = {t, id, c, ts: new Date().toISOString()};
  aplicarEdicion(DB, e); PEND.push(e); guardarPend(); guardarLocal(); construir();
  const v = S.v; go(v, false); t === 'fam' ? openFam(id) : openCamp(id);
  if (ls(K_TOK) && ls(K_PW)) { try { await subirEdiciones(ls(K_PW), ls(K_TOK)); toast('✔ Guardado y subido'); go(S.v, false); } catch (err) { toast('Guardado aquí; no se pudo subir: ' + err.message); go(S.v, false); } }
  else toast('Guardado en este dispositivo. Falta subirlo (aviso arriba).');
}
async function subirEdiciones(pw, tok) {
  const H = {Authorization: 'Bearer ' + tok, Accept: 'application/vnd.github+json'}, api = `https://api.github.com/repos/${REPO}/contents/${RUTA}`;
  for (let i = 0; i < 3; i++) {
    let base = null, sha; const g = await fetch(api + '?ref=main&t=' + Date.now(), {headers: H});
    if (g.status === 200) {
      sha = (await g.json()).sha;
      const bj = await (await fetch(`https://api.github.com/repos/${REPO}/git/blobs/${sha}`, {headers: H})).json();
      base = await descifrar(JSON.parse(atob(bj.content.replace(/\s/g, ''))), pw);
    } else if (g.status !== 404) throw new Error(g.status === 401 || g.status === 403 ? 'token sin permiso' : 'GitHub ' + g.status);
    if (!base) base = JSON.parse(JSON.stringify(DB));
    PEND.forEach(e => aplicarEdicion(base, e));
    const env = await cifrar(base, pw);
    const p = await fetch(api, {method: 'PUT', headers: {...H, 'Content-Type': 'application/json'}, body: JSON.stringify({message: 'Editar datos (app web)', content: btoa(JSON.stringify(env)), branch: 'main', ...(sha ? {sha} : {})})});
    if (p.ok) { base.rev = env.upd; DB = base; PEND = []; guardarPend(); guardarLocal(); construir(); if (typeof postSubida === 'function') postSubida(); return true; }
    if (p.status !== 409 && p.status !== 422) throw new Error(p.status === 401 || p.status === 403 || p.status === 404 ? 'token sin permiso de escritura' : 'GitHub ' + p.status);
  }
  throw new Error('se editó al mismo tiempo en otro lugar; reintenta');
}
async function subirPendientes() {
  let pw = ls(K_PW), tok = ls(K_TOK);
  if (!pw || !tok) {
    const r = await dlg('Subir cambios', 'Ingresa la clave de los datos y el token de GitHub.', [{id: 'pw', label: 'Clave de los datos', type: 'password', value: pw || ''}, {id: 'tok', label: 'Token de GitHub', type: 'password', value: tok || ''}, {id: 'rec', label: 'Recordar en este dispositivo', type: 'checkbox', value: true}], 'Subir');
    if (!r || !r.pw || !r.tok) return false; pw = r.pw; tok = r.tok; if (r.rec) { ls(K_PW, pw); ls(K_TOK, tok); }
  }
  try { await subirEdiciones(pw, tok); toast('✔ Cambios subidos'); return true; } catch (e) { alert('No se pudo subir.\n' + e.message); return false; }
}
function descargarCopia() {
  const wb = XLSX.utils.book_new();
  XLSX.utils.book_append_sheet(wb, XLSX.utils.json_to_sheet(DB.familias), 'Familias');
  XLSX.utils.book_append_sheet(wb, XLSX.utils.json_to_sheet(DB.campamentos), 'Campamentos');
  XLSX.utils.book_append_sheet(wb, XLSX.utils.aoa_to_sheet([['Parametro', 'Valor'], ...Object.entries(DB.params || {})]), 'Parametros');
  XLSX.writeFile(wb, 'Copia_Base_Datos_Tome.xlsx');
}
function barraPend() {
  if (!PEND.length) return;
  const d = document.createElement('div'); d.className = 'alert pendbar';
  d.innerHTML = `✏️ <b>${PEND.length}</b> cambio(s) sin subir <button class="btn" style="padding:6px 12px;margin-left:8px" data-act="subirpend">Subir</button>`;
  $('#view').prepend(d);
}

// ------------------------------------------------------------------ utilidades UI
function vaciarMapas() { MAPS.forEach(m => { try { m.remove(); } catch (e) {} }); MAPS = []; }
function chipGestion(g) { return `<span class="badge">${dot(PAL_GESTION[g] || '#8d99ae')}${esc(g)}</span>`; }
function chipDestino(d) { return `<span class="badge">${dot(PAL_DESTINO[d] || '#ccc')}${esc(d)}</span>`; }
function sinDatos() {
  return `<div class="card empty"><div class="big">📂</div><h3>Falta cargar tu base de datos</h3>
    <p>Para ver proyectos y familias, carga el archivo <b>Base_Datos_Tome.xlsx</b>. Se lee en este dispositivo y <b>no se sube a ningún servidor</b>.</p>
    <div class="row"><button class="btn" data-act="sync">☁️ Buscar datos actualizados</button><button class="btn sec" data-act="cargar">Cargar Excel</button></div></div>`;
}
function kpi(v, l, sub, color) { return `<div class="kpi" style="border-color:${color || 'var(--azul)'}"><b>${v}</b><span>${l}</span>${sub ? `<small>${sub}</small>` : ''}</div>`; }
function dl(pairs) {
  const p = pairs.filter(([, v]) => v != null && v !== '' && v !== false);
  return p.length ? `<dl class="dl">${p.map(([k, v]) => `<dt>${esc(k)}</dt><dd>${v}</dd>`).join('')}</dl>` : '<p class="note">Sin datos</p>';
}
function tileLayers(map) {
  const sat = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}', {maxZoom: 19, attribution: 'Imagen: Esri'});
  const osm = L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {maxZoom: 19, attribution: '© OpenStreetMap'});
  sat.addTo(map); map._base = 'sat';
  map._toggleBase = () => { if (map._base === 'sat') { map.removeLayer(sat); osm.addTo(map); map._base = 'osm'; } else { map.removeLayer(osm); sat.addTo(map); map._base = 'sat'; } return map._base; };
}
function nuevoMapa(el, center = [-36.61, -72.95], zoom = 12) {
  const m = L.map(el, {zoomControl: false, attributionControl: true, fadeAnimation: false, zoomAnimation: false, markerZoomAnimation: false}).setView(center, zoom);
  L.control.zoom({position: 'topright'}).addTo(m);
  tileLayers(m); MAPS.push(m);
  const Loc = L.Control.extend({onAdd() { const d = L.DomUtil.create('div', 'locbtn'); d.innerHTML = '📍'; d.title = 'Mi ubicación';
    d.onclick = e => { e.stopPropagation(); m.locate({setView: true, maxZoom: 17}); }; return d; }});
  new Loc({position: 'topright'}).addTo(m);
  let marca = null;
  m.on('locationfound', e => { if (marca) m.removeLayer(marca); marca = L.circleMarker(e.latlng, {radius: 8, color: '#fff', weight: 3, fillColor: '#2563eb', fillOpacity: 1}).addTo(m); });
  m.on('locationerror', () => alert('No se pudo obtener tu ubicación. Revisa el permiso del navegador.'));
  setTimeout(() => { try { if (m._container && m._container.isConnected) m.invalidateSize(); } catch (e) {} }, 150);
  return m;
}
function leyenda(map, items) {
  const C = L.control({position: 'bottomleft'});
  C.onAdd = () => { const d = L.DomUtil.create('div', 'leyenda'); d.innerHTML = items.map(([c, t]) => `<div><i style="background:${c}"></i>${esc(t)}</div>`).join(''); return d; };
  C.addTo(map);
}
function etiquetas(map, lista, minZoom) {   // lista: [{ll, txt}]
  const g = L.layerGroup();
  lista.forEach(o => L.marker(o.ll, {icon: L.divIcon({className: 'lbl', html: esc(o.txt), iconSize: [90, 14], iconAnchor: [45, 7]}), interactive: false}).addTo(g));
  const upd = () => { if (map.getZoom() >= minZoom) g.addTo(map); else map.removeLayer(g); };
  map.on('zoomend', upd); upd();
}
const centro = ring => [ring.reduce((a, p) => a + p[0], 0) / ring.length, ring.reduce((a, p) => a + p[1], 0) / ring.length];
function famPorSitio() { const m = new Map(); FAM.forEach(f => { if (f.Campamento && f.Sitio) { const k = f.Campamento + '|' + f.Sitio; if (!m.has(k) || (f.es_hogar && !m.get(k).es_hogar)) m.set(k, f); } }); return m; }

// ------------------------------------------------------------------ SANKEY (SVG)
function sankey(host, layers, links, opt = {}) {
  const W = opt.w || 860, ML = opt.ml || 175, MR = opt.mr || 185, NW = 14, GAP = 9, MT = 8;
  const nodes = []; const byId = new Map();
  layers.forEach((L_, li) => L_.forEach(n => { const o = {...n, layer: li, in: 0, out: 0, lin: [], lout: []}; nodes.push(o); byId.set(n.id, o); }));
  links = links.filter(l => l.v > 0 && byId.has(l.s) && byId.has(l.t));
  links.forEach(l => { byId.get(l.s).out += l.v; byId.get(l.t).in += l.v; byId.get(l.s).lout.push(l); byId.get(l.t).lin.push(l); });
  nodes.forEach(n => n.value = Math.max(n.in, n.out));
  const maxN = Math.max(...layers.map(l => l.length));
  const H = Math.max(opt.h || 420, maxN * 34);
  let scale = Infinity;
  layers.forEach(L_ => { const tot = L_.reduce((a, n) => a + byId.get(n.id).value, 0); if (tot > 0) scale = Math.min(scale, (H - MT * 2 - GAP * (L_.length - 1)) / tot); });
  const MINH = 5;
  layers.forEach(L_ => { let y = MT; L_.forEach(n => { const o = byId.get(n.id); o.h = Math.max(MINH, o.value * scale); o.y = y; y += o.h + GAP; }); });
  const x = li => ML + li * ((W - ML - MR - NW) / (layers.length - 1));
  nodes.forEach(n => n.x = x(n.layer));
  nodes.forEach(n => { n.lout.sort((a, b) => byId.get(a.t).y - byId.get(b.t).y); n.lin.sort((a, b) => byId.get(a.s).y - byId.get(b.s).y); });
  nodes.forEach(n => { let oy = n.y, iy = n.y; n.lout.forEach(l => { l.w = Math.max(1, l.v * scale); l.sy = oy + l.w / 2; oy += l.w; });
    n.lin.forEach(l => { l.ty = iy + Math.max(1, l.v * scale) / 2; iy += Math.max(1, l.v * scale); }); });
  let svg = `<svg width="${W}" height="${H}" viewBox="0 0 ${W} ${H}" role="img">`;
  links.forEach(l => { const a = byId.get(l.s), b = byId.get(l.t), x0 = a.x + NW, x1 = b.x, xm = (x0 + x1) / 2;
    svg += `<path d="M${x0},${l.sy} C${xm},${l.sy} ${xm},${l.ty} ${x1},${l.ty}" fill="none" stroke="${l.color || a.color}" stroke-opacity=".42" stroke-width="${l.w}"><title>${esc(a.name)} → ${esc(b.name)}: ${l.v}</title></path>`; });
  nodes.forEach(n => { svg += `<rect x="${n.x}" y="${n.y}" width="${NW}" height="${n.h}" rx="3" fill="${n.color}"><title>${esc(n.name)}: ${n.value}</title></rect>`; });
  const last = layers.length - 1;
  nodes.forEach(n => { const cy = n.y + n.h / 2 + 4; const t = `${esc(n.name)} (${n.value})`;
    if (n.layer === 0) svg += `<text x="${n.x - 6}" y="${cy}" text-anchor="end">${t}</text>`;
    else if (n.layer === last) svg += `<text x="${n.x + NW + 6}" y="${cy}" font-weight="700">${t}</text>`;
    else svg += `<text class="halo" x="${n.x + NW + 6}" y="${cy}">${t}</text>`; });
  svg += '</svg>';
  host.innerHTML = svg;
}
function sankeyZaf(host) {
  const z = FAM.filter(f => f.Proyecto === 'Zafarrancho' && f.es_hogar);
  if (!z.length) { host.innerHTML = '<p class="note" style="padding:14px">Sin familias de Zafarrancho en la base.</p>'; return; }
  const camps = [...new Set(z.map(f => f.campf))].sort((a, b) => z.filter(f => f.campf === b).length - z.filter(f => f.campf === a).length);
  const colC = {}; camps.forEach((c, i) => colC[c] = PAL_CAMPS[i % PAL_CAMPS.length]);
  const fin = f => f.cupo ? 'CUPO EN ZAFARRANCHO' : /^Revisar/.test(f.nodo) ? 'Por revisar' : 'No va / se queda';
  const colF = {'CUPO EN ZAFARRANCHO': '#1b9e77', 'No va / se queda': '#d95f02', 'Por revisar': '#8d99ae'};
  const cnt = (fn) => { const m = new Map(); z.forEach(f => { const k = fn(f); m.set(k, (m.get(k) || 0) + 1); }); return m; };
  const et = ORDEN_ETAPAS.filter(e => z.some(f => etapa(f.nodo) === e));
  const L0 = camps.map(c => ({id: 'c:' + c, name: c.replace('Regulares (sin campamento)', 'Regulares'), color: colC[c]}));
  const L1 = et.map(e => ({id: 'e:' + e, name: e, color: '#64748b'}));
  const L2 = Object.keys(colF).filter(k => z.some(f => fin(f) === k)).map(k => ({id: 'f:' + k, name: k, color: colF[k]}));
  const links = [];
  cnt(f => f.campf + '||' + etapa(f.nodo)).forEach((v, k) => { const [c, e] = k.split('||'); links.push({s: 'c:' + c, t: 'e:' + e, v, color: colC[c]}); });
  cnt(f => etapa(f.nodo) + '||' + fin(f)).forEach((v, k) => { const [e, d] = k.split('||'); links.push({s: 'e:' + e, t: 'f:' + d, v, color: colF[d]}); });
  sankey(host, [L0, L1, L2], links, {h: 440});
}
function sankeyQui(host) {
  const q = FAM.filter(f => f.Proyecto === 'Quichiuto');
  if (!q.length) { host.innerHTML = '<p class="note" style="padding:14px">Sin sitios de Quichiuto en la base.</p>'; return; }
  const cond = f => f.es_hogar ? f.condicion : 'Sin hogar';
  const colO = {'Trabaja del mar': '#56B4E9', 'Pensionado/a': '#009E73', 'No trabaja en el mar': '#E69F00', 'Sede / bodega / taller': '#D55E00', 'Sin información': '#8d99ae'};
  const colC = {'Hábil': '#1b9e77', 'No hábil': '#d95f02', 'Sin determinar': '#8d99ae', 'Sin hogar': '#bab0ac'};
  // Solo las familias hábiles van al proyecto; las no hábiles toman la salida autogestionada.
  const fin = f => !f.es_hogar ? 'Sitios sin hogar' : f.Habil === 'Sí' ? (f.excluido ? 'Salida autogestionada' : 'Familias del proyecto') : f.Habil === 'No' ? 'Salida autogestionada' : 'Por revisar';
  const colF = {'Familias del proyecto': '#2a9d8f', 'Salida autogestionada': '#e76f51', 'Por revisar': '#8d99ae', 'Sitios sin hogar': '#bab0ac'};
  const has = (fn, k) => q.some(f => fn(f) === k);
  const L0 = Object.keys(colO).filter(k => has(f => f.ocup, k)).map(k => ({id: 'o:' + k, name: k, color: colO[k]}));
  const L1 = Object.keys(colC).filter(k => has(cond, k)).map(k => ({id: 'c:' + k, name: k, color: colC[k]}));
  const L2 = Object.keys(colF).filter(k => has(fin, k)).map(k => ({id: 'f:' + k, name: k, color: colF[k]}));
  const cnt = fn => { const m = new Map(); q.forEach(f => { const k = fn(f); m.set(k, (m.get(k) || 0) + 1); }); return m; };
  const links = [];
  cnt(f => f.ocup + '||' + cond(f)).forEach((v, k) => { const [a, b] = k.split('||'); links.push({s: 'o:' + a, t: 'c:' + b, v, color: colO[a]}); });
  cnt(f => cond(f) + '||' + fin(f)).forEach((v, k) => { const [a, b] = k.split('||'); links.push({s: 'c:' + a, t: 'f:' + b, v, color: colC[a]}); });
  sankey(host, [L0, L1, L2], links, {h: 340, w: 940, mr: 260});
}

// ------------------------------------------------------------------ VISTAS
const VIEWS = {camp: viewCamp, proy: viewProy, fam: viewFam, sol: viewSol, datos: viewDatos};
const TITULOS = {camp: ['Campamentos', 'Comuna de Tomé'], proy: ['Proyectos', 'Zafarrancho · Caleta Quichiuto'], fam: ['Familias', 'Datos de las familias'], sol: ['Solicitudes', 'Ingreso de familias'], datos: ['Datos', 'Cargar y actualizar']};
const TITULOS_DIR = {camp: ['Campamentos', 'Comuna de Tomé'], proy: ['Zafarrancho', 'Proyecto habitacional'], fam: ['Familias', 'Inscritas en Zafarrancho'], sol: ['Solicitudes', 'Ingreso de familias nuevas'], datos: ['Mi cuenta', 'Comité Los Pinos']};
function go(v, push = true) {
  S.v = v; vaciarMapas(); closeSheet(true);
  $$('#tabs button').forEach(b => b.classList.toggle('on', b.dataset.v === v));
  const T = (esDir() ? TITULOS_DIR : TITULOS)[v]; $('#titulo').textContent = T[0]; $('#subtitulo').textContent = T[1];
  if (esVis() && (v === 'sol' || v === 'datos')) { v = 'camp'; S.v = v; }
  document.body.classList.toggle('dirmode', esDir()); document.body.classList.toggle('vismode', esVis());
  VIEWS[v]();
  if (!soloLec()) barraPend();
  if (esVis()) $('#subtitulo').textContent += ' · Solo lectura';
  if (!document.body.classList.contains('gate')) { const mv = $('#view'); if (mv && !$('.mapbox', mv)) mv.insertAdjacentHTML('beforeend', '<div class="pie"><img src="banner.png" alt="Trabajando para usted"></div>'); }
  if (push) history.replaceState({v}, '', '#' + v);
  window.scrollTo(0, 0);
}

// ---- Campamentos
function viewCamp() {
  const main = $('#view');
  const lista = CAMPS.filter(c => S.gest === 'all' || c.Gestion === S.gest);
  const conteo = g => CAMPS.filter(c => c.Gestion === g).length;
  let h = `<div class="seg"><button data-act="ctab" data-v="lista" class="${S.campTab === 'lista' ? 'on' : ''}">☰ Lista</button><button data-act="ctab" data-v="mapa" class="${S.campTab === 'mapa' ? 'on' : ''}">🗺 Mapa</button></div>`;
  if (!DB) h += `<div class="alert">Estás viendo solo los datos públicos del catastro (CNC). <a href="#datos" data-act="irdatos"><b>Carga tu base</b></a> para ver gestión, proyectos y familias.</div>`;
  else if (!esDir()) h += `<div class="chips"><button class="chip ${S.gest === 'all' ? 'on' : ''}" data-act="gest" data-v="all">Todos<span class="n">${CAMPS.length}</span></button>${GESTIONES.filter(g => conteo(g)).map(g => `<button class="chip ${S.gest === g ? 'on' : ''}" data-act="gest" data-v="${esc(g)}">${esc(g)}<span class="n">${conteo(g)}</span></button>`).join('')}</div>`;
  if (S.campTab === 'lista') {
    h += lista.map(c => `<div class="card tap" data-act="camp" data-id="${esc(c.Campamento)}">
      <div class="row" style="justify-content:space-between"><h3>${esc(c.Campamento)}</h3>${DB && !esDir() ? chipGestion(c.Gestion) : ''}</div>
      <div class="sub">${[c.Comuna, c.hogares ? c.hogares + ' hogares en la base' : (c.Hogares_Catastro != null ? c.Hogares_Catastro + ' hogares (catastro CNC)' : null), c.Propiedad ? 'Terreno ' + c.Propiedad.toLowerCase() : null].filter(Boolean).map(esc).join(' · ')}</div>
      <div class="row" style="margin-top:8px">${c.Proyecto ? `<span class="badge">${dot(PAL_PROY[c.Proyecto] || '#999')}${esc(c.Proyecto)}</span>` : ''}${c.Situacion ? `<span class="badge" style="background:#fdeceb;color:#b42318">${esc(c.Situacion)}</span>` : ''}${c.alineacion && /Distinta/.test(c.alineacion) ? '<span class="badge" style="background:#fff7e0">⚠ Estrategia distinta al CNC</span>' : ''}</div></div>`).join('') || '<div class="card empty">Ningún campamento con ese filtro.</div>';
    main.innerHTML = h;
  } else {
    h += `<div id="mapaCamp" class="mapbox" style="height:calc(100dvh - var(--top) - var(--nav) - 175px);min-height:320px;border-radius:14px;overflow:hidden"></div>`;
    main.innerHTML = h;
    const m = nuevoMapa('mapaCamp'); const lab = []; const bounds = [];
    lista.forEach(c => { if (!c.cnc) return;
      const col = esDir() ? (PAL_PROY[c.Proyecto] || '#8d99ae') : PAL_GESTION[c.Gestion];
      const p = L.polygon(c.cnc.coords, {color: '#fff', weight: 2.5, fillColor: col, fillOpacity: .6}).addTo(m);
      p.on('click', () => openCamp(c.Campamento)); p.bindTooltip(c.Campamento, {sticky: true});
      bounds.push(p.getBounds()); lab.push({ll: centro(c.cnc.coords), txt: c.Campamento});
      L.circleMarker(centro(c.cnc.coords), {radius: 7, color: '#fff', weight: 2, fillColor: col, fillOpacity: 1}).addTo(m).on('click', () => openCamp(c.Campamento));   // visible aunque el polígono sea pequeño
    });
    if (bounds.length) m.fitBounds(bounds.reduce((a, b) => a.extend(b)), {padding: [30, 30], animate: false});
    etiquetas(m, lab, 14);
    leyenda(m, esDir() ? [[PAL_PROY.Zafarrancho, 'Proyecto Zafarrancho'], ['#8d99ae', 'Sin proyecto']] : DB ? GESTIONES.filter(g => lista.some(c => c.Gestion === g)).map(g => [PAL_GESTION[g], g]) : [['#8d99ae', 'Campamento (CNC)']]);
    const b = document.createElement('button'); b.className = 'chip'; b.textContent = '🛰 / 🗺 Fondo'; b.style.cssText = 'position:absolute;z-index:500;left:10px;top:10px';
    b.onclick = () => m._toggleBase(); $('#mapaCamp').appendChild(b);
  }
}
function openCamp(name) {
  const c = CAMPS.find(x => x.Campamento === name); if (!c) return;
  const gm = (c.Lat && c.Lon) ? `https://www.google.com/maps?q=${c.Lat},${c.Lon}` : null;
  const html = `<h2>${esc(c.Campamento)}</h2>
    <div class="row" style="margin:6px 0 4px">${DB && !esDir() ? chipGestion(c.Gestion) : ''}${c.Proyecto ? `<span class="badge">${dot(PAL_PROY[c.Proyecto] || '#999')}${esc(c.Proyecto)}</span>` : ''}${c.Situacion ? `<span class="badge" style="background:#fdeceb;color:#b42318">${esc(c.Situacion)}</span>` : ''}</div>
    <div class="note">${esc(c.Nombre_CNC || '')} · folio ${esc(c.Folio || '—')} · ${esc(c.Comuna || '')}</div>
    <div id="miniMap" class="mapmini"></div>
    <div class="row" style="margin-bottom:6px">${gm ? `<a class="btn sec" href="${gm}" target="_blank" rel="noopener">📍 Cómo llegar</a>` : ''}${DB && !soloLec() ? `<button class="btn sec" data-act="editcamp" data-id="${esc(c.Campamento)}">✏️ Editar</button>` : ''}${c.hogares ? `<button class="btn sec" data-act="verfam" data-id="${esc(c.Campamento)}">👨‍👩‍👧 Ver ${c.hogares} familias</button>` : ''}</div>
    ${c.alineacion && /Distinta/.test(c.alineacion) ? `<div class="alert">⚠ La estrategia del proyecto (${esc(c.estrProy)}) es distinta a la del CNC (${esc(c.Estrategia_CNC)}).</div>` : ''}
    ${esDir() ? '' : `<h2 class="sec">Gestión</h2><div class="card">${dl([['Decisión', DB ? esc(c.Gestion) : null], ['Por qué', esc(c.Motivo_Gestion)], ['Unidad a la que se deriva', esc(c.Unidad_Destino)], ['Responsable', esc(c.Responsable)],
      ['Prioridad', esc(c.Prioridad)], ['Próxima acción', esc(c.Proxima_Accion)], ['Fecha', esc(c.Fecha_Proxima_Accion)], ['Observaciones', esc(c.Observaciones)]])}</div>`}
    <h2 class="sec">Terreno y propietario</h2><div class="card">${dl([['Tipo de propiedad', esc(c.Propiedad)], ['Propietario(s)', esc(c.Propietario)], ['Rol de avalúo', esc(c.Rol_Predio)], ['Fuente del dato', esc(c.Fuente_Datos)], ['Superficie', c.Superficie_ha != null ? num(c.Superficie_ha) + ' ha' : null]])}</div>
    <h2 class="sec">Cifras</h2><div class="card">${dl([['Hogares según catastro CNC', num(c.Hogares_Catastro)], ['Hogares según censo CNC', num(c.Hogares_Censo)], ['Hogares en tu base', DB ? num(c.hogares) : null],
      ['Hábiles / no hábiles', DB && c.hogares ? `${c.habiles} / ${c.nohabiles}` : null], ['Cupos en Zafarrancho', c.cupos ? num(c.cupos) : null]])}</div>
    ${esDir() ? '' : `<h2 class="sec">Estrategia</h2><div class="card">${dl([['Según CNC', esc(c.Estrategia_CNC)], ['Estrategia propia', esc(c.Estrategia_Propia)], ['Del proyecto', esc(c.estrProy)], ['Alineación', esc(c.alineacion)], ['Estado CNC', esc(c.Estado_CNC)], ['Ingreso al catastro', esc(c.Ingreso_CNC)]])}</div>`}`;
  openSheet(html);
  setTimeout(() => {
    const el = $('#miniMap'); if (!el || !el.isConnected || el._leaflet_id) return;
    const m = nuevoMapa(el, [c.Lat || -36.61, c.Lon || -72.95], 16); const bs = [];
    if (c.cnc) { const p = L.polygon(c.cnc.coords, {color: '#fff', weight: 3, dashArray: '6 4', fillColor: '#ffffff', fillOpacity: .08}).addTo(m); bs.push(p.getBounds()); }
    const fs = famPorSitio();
    BASE.sitios.filter(s => s.Campamento === c.Campamento).forEach(s => {
      const f = fs.get(s.Campamento + '|' + s.Sitio); const cond = f ? (f.es_hogar ? f.condicion : 'Sin hogar') : null;
      const col = !f ? '#ffffff' : (cond === 'Sin hogar' ? '#bab0ac' : PAL_HABIL[cond]);
      const p = L.polygon(s.coords, {color: '#fff', weight: 1.2, fillColor: col, fillOpacity: .75}).addTo(m);
      p.bindTooltip(`Sitio ${s.Sitio}${s.Nota ? ' (' + s.Nota + ')' : ''}${f ? ' · ' + (f.Nombre || '') : ''}`, {sticky: true});
      if (f) p.on('click', () => openFam(f.ID_Jefe_Hogar));
      bs.push(p.getBounds());
    });
    if (bs.length) m.fitBounds(bs.reduce((a, b) => a.extend(b)), {padding: [20, 20], maxZoom: 19, animate: false});
  }, 60);
}

// ---- Proyectos
function viewProy() {
  const main = $('#view');
  if (esDir()) S.proyTab = 'zaf';
  let h = esDir() ? '' : `<div class="seg"><button data-act="ptab" data-v="zaf" class="${S.proyTab === 'zaf' ? 'on' : ''}">Zafarrancho</button><button data-act="ptab" data-v="qui" class="${S.proyTab === 'qui' ? 'on' : ''}">Caleta Quichiuto</button></div>`;
  if (!DB) { main.innerHTML = h + sinDatos(); return; }
  h += S.proyTab === 'zaf' ? htmlZaf() : htmlQui();
  main.innerHTML = h;
  if (S.proyTab === 'zaf') sankeyZaf($('#sk'));
  else { sankeyQui($('#sk')); mapaQui(); }
}
function htmlZaf() {
  const z = FAM.filter(f => f.Proyecto === 'Zafarrancho' && f.es_hogar), camp = z.filter(f => f.Origen === 'Campamento');
  const cabida = param('Zafarrancho_Meta_Cupos', 142), pct = param('Zafarrancho_Pct_Meta_Campamentos', 0.5);
  const reservas = FAM.filter(f => f.reserva).length;
  const cupos = z.filter(f => f.cupo).length, cc = camp.filter(f => f.cupo).length, metaC = Math.round(cabida * pct);
  const por = [...new Set(camp.map(f => f.campf))].map(n => {
    const a = camp.filter(f => f.campf === n); return {n, t: a.length, h: a.filter(f => f.Habil === 'Sí').length, nh: a.filter(f => f.Habil === 'No').length, c: a.filter(f => f.cupo).length, p: a.filter(f => f.Habil === 'Sí' && f.Aplicado !== 'Sí').length};
  }).sort((a, b) => b.t - a.t);
  const reg = z.filter(f => f.Origen === 'Regular');
  const sum = k => por.reduce((a, r) => a + r[k], 0);
  const dest = {}; z.concat(FAM.filter(f => f.reserva)).forEach(f => dest[f.destino] = (dest[f.destino] || 0) + 1);
  const dmax = Math.max(1, ...Object.values(dest));
  return `<div class="kpis">
      <div class="kpi" style="border-color:var(--ok)"><b>${cupos} <small style="display:inline;font-size:15px">/ ${cabida}</small></b><span>Cupos del proyecto</span><div class="bar"><div style="width:${Math.min(100, 100 * cupos / cabida)}%"></div></div><small>${cabida - cupos >= 0 ? 'quedan ' + (cabida - cupos) + ' por completar' : 'sobran ' + (cupos - cabida)}</small></div>
      <div class="kpi" style="border-color:#4e79a7"><b>${cc} <small style="display:inline;font-size:15px">/ ${metaC}</small></b><span>Cupos desde campamentos</span><div class="bar"><div style="width:${Math.min(100, 100 * cc / Math.max(1, metaC))}%;background:#4e79a7"></div></div><small>meta ${Math.round(pct * 100)}%</small></div>
      ${kpi(reg.length, 'Familias regulares', 'ingresan al proyecto', '#0b6e4f')}
      ${kpi(z.filter(f => /^Revisar/.test(f.nodo)).length, 'Por revisar', 'datos incompletos', '#8d99ae')}${reservas ? kpi(reservas, 'Cupos reservados', 'en otro proyecto (CNT, DS19, AVC), aparte de los ' + cabida, '#5b8def') : ''}</div>
    <h2 class="sec">Gráfico de migración</h2>
    <p class="note" style="margin:0 2px 6px">De dónde viene cada familia, en qué etapa del embudo está y dónde termina. Desliza el gráfico hacia el lado para verlo completo.</p>
    <div class="sk-wrap" id="sk"></div>
    <h2 class="sec">Por campamento</h2>
    <div class="tw"><table class="t"><tr><th>Campamento</th><th>Total</th><th>Háb.</th><th>No háb.</th><th>Cupos</th><th>Pot.</th></tr>
      ${por.map(r => `<tr><td>${esc(r.n)}</td><td>${r.t}</td><td>${r.h}</td><td>${r.nh}</td><td>${r.c}</td><td>${r.p}</td></tr>`).join('')}
      <tr class="tot"><td>Subtotal campamentos</td><td>${sum('t')}</td><td>${sum('h')}</td><td>${sum('nh')}</td><td>${sum('c')}</td><td>${sum('p')}</td></tr>
      <tr><td>Familias regulares</td><td>${reg.length}</td><td>${reg.length}</td><td>0</td><td>${reg.filter(f => f.cupo).length}</td><td>—</td></tr>
      <tr class="tot"><td>TOTAL</td><td>${z.length}</td><td>${sum('h') + reg.length}</td><td>${sum('nh')}</td><td>${cupos}</td><td>${sum('p')}</td></tr></table></div>
    <p class="note" style="margin:4px 2px">Potencial = familias hábiles cuyo subsidio aún no está aplicado.</p>
    <h2 class="sec">Dónde quedan las familias</h2><div class="card">
      ${Object.entries(dest).sort((a, b) => b[1] - a[1]).map(([d, v]) => `<div class="destbar" data-act="famdest" data-id="${esc(d)}" style="cursor:pointer"><span class="l">${esc(d)}</span><span class="v">${v}</span><span class="b"><i style="width:${100 * v / dmax}%;background:${PAL_DESTINO[d] || '#999'}"></i></span></div>`).join('')}
      <p class="note">Toca una fila para ver esas familias.</p></div>`;
}
function htmlQui() {
  const q = FAM.filter(f => f.Proyecto === 'Quichiuto'), hog = q.filter(f => f.es_hogar);
  const cabida = param('Quichiuto_Cabida', 31), hab = hog.filter(f => f.Habil === 'Sí' && !f.excluido).length, excl = hog.filter(f => f.excluido).length, nh = hog.filter(f => f.Habil === 'No').length;
  const pend = Math.max(0, cabida - hab);
  const lista = q.slice().sort((a, b) => (parseInt(a.Sitio) || 0) - (parseInt(b.Sitio) || 0));
  return `<div class="alert" style="background:#e8f5f1;border-color:var(--teal)">Proyecto con <b>${cabida} cupos</b>, solo para familias de la caleta. Las familias <b>no hábiles no van al proyecto</b>: toman la <b>salida autogestionada</b>.</div>
    <div class="kpis">
      <div class="kpi" style="border-color:var(--ok)"><b>${hab} <small style="display:inline;font-size:15px">/ ${cabida}</small></b><span>Cupos ocupados</span><div class="bar"><div style="width:${Math.min(100, 100 * hab / cabida)}%"></div></div><small>${hab > cabida ? 'sobran ' + (hab - cabida) : 'proyecto de ' + cabida + ' cupos'}</small></div>
      ${kpi(pend, 'Cupos libres', 'del proyecto, aún sin ocupar', '#e6ab02')}${kpi(nh + excl, 'Salida autogestionada', excl ? nh + ' no hábiles + ' + excl + ' hábil fuera por decisión de la asamblea' : 'familias no hábiles', '#d95f02')}${kpi(q.length - hog.length, 'Sitios sin hogar', 'bodega, sede, vacíos…', '#bab0ac')}</div>
    <h2 class="sec">Mapa de sitios</h2><div id="mapaQui" class="mapproy"></div>
    <h2 class="sec">Gráfico de migración</h2>
    <p class="note" style="margin:0 2px 6px">Ocupación de cada sitio → condición → resultado. Las familias no hábiles, y las hábiles que la asamblea dejó fuera, toman la salida autogestionada. Desliza para verlo completo.</p>
    <div class="sk-wrap" id="sk"></div>
    <h2 class="sec">Sitios (${q.length})</h2>
    ${lista.map(f => `<div class="card tap" data-act="fam" data-id="${esc(f.ID_Jefe_Hogar)}"><div class="row" style="justify-content:space-between"><h3>Sitio ${esc(f.Sitio || '?')} · ${esc(f.Nombre || '(sin nombre)')}</h3><span class="badge">${dot(f.es_hogar ? PAL_HABIL[f.condicion] : '#bab0ac')}${esc(f.es_hogar ? f.condicion : f.Tipo_Sitio)}</span></div><div class="sub">${[f.es_hogar ? null : f.Tipo_Sitio, f.ocup, f.Integrantes_Hogar != null ? f.Integrantes_Hogar + ' ocupantes' : null].filter(Boolean).map(esc).join(' · ')}</div></div>`).join('')}`;
}
function mapaQui() {
  const el = $('#mapaQui'); if (!el) return;
  const m = nuevoMapa(el, [-36.6247, -72.957], 18); const fs = famPorSitio(); const bs = []; const lab = [];
  BASE.sitios.filter(s => s.Campamento === 'Caleta Quichiuto').forEach(s => {
    const f = fs.get(s.Campamento + '|' + s.Sitio), cond = f ? (f.es_hogar ? f.condicion : 'Sin hogar') : null;
    const col = !f ? '#ffffff' : (cond === 'Sin hogar' ? '#bab0ac' : PAL_HABIL[cond]);
    const p = L.polygon(s.coords, {color: '#fff', weight: 1.2, fillColor: col, fillOpacity: .8}).addTo(m);
    p.bindTooltip(`Sitio ${s.Sitio}${f ? ' · ' + (f.Nombre || '') : ''}`, {sticky: true});
    if (f) p.on('click', () => openFam(f.ID_Jefe_Hogar));
    bs.push(p.getBounds()); lab.push({ll: centro(s.coords), txt: s.Sitio});
  });
  if (bs.length) m.fitBounds(bs.reduce((a, b) => a.extend(b)), {padding: [10, 10], maxZoom: 20, animate: false});
  etiquetas(m, lab, 18);
  leyenda(m, [[PAL_HABIL['Hábil'], 'Hábil'], [PAL_HABIL['No hábil'], 'No hábil'], ['#bab0ac', 'Sin hogar'], ['#8d99ae', 'Sin determinar'], ['#ffffff', 'Sin familia']]);
}

// ---- Familias
function filtradas() {
  const F = S.fam, ws = norm(F.q).split(/\s+/).filter(Boolean);
  return FAM.filter(f => (!F.proy || f.proyLabel === F.proy) && (!F.camp || f.campf === F.camp) && (!F.dest || f.destino === F.dest) && (!F.cond || f.condicion === F.cond) && ws.every(w => f.q.includes(w)))
    .sort((a, b) => (a.campf).localeCompare(b.campf) || ((parseInt(a.Sitio) || 9999) - (parseInt(b.Sitio) || 9999)) || norm(a.Nombre).localeCompare(norm(b.Nombre)));
}
function viewFam() {
  const main = $('#view');
  if (!DB) { main.innerHTML = sinDatos(); return; }
  const opts = (arr, sel, ph) => `<option value="">${ph}</option>` + arr.map(x => `<option ${x === sel ? 'selected' : ''}>${esc(x)}</option>`).join('');
  const F = S.fam, campsL = [...new Set(FAM.map(f => f.campf))].sort(), destL = [...new Set(FAM.map(f => f.destino))].sort();
  main.innerHTML = `<div class="sticky"><input type="search" id="fq" placeholder="🔎 Buscar por nombre, RUN, campamento o sitio" value="${esc(F.q)}" autocomplete="off">
    <div class="filters"><select id="fp" ${esDir() ? 'hidden' : ''}>${opts(['Zafarrancho', 'Quichiuto', OTROS.CNT, OTROS.DS19, OTROS.AVC, SIN_PROY], F.proy, 'Todos los proyectos')}</select><select id="fc">${opts(campsL, F.camp, 'Todos los campamentos')}</select>
    <select id="fd">${opts(destL, F.dest, 'Cualquier destino')}</select><select id="fh">${opts(['Hábil', 'No hábil', 'Sin determinar'], F.cond, 'Cualquier condición')}</select></div>
    <div class="note" id="fcount"></div></div><div id="famList"></div>`;
  const upd = () => { S.fam.q = $('#fq').value; S.fam.proy = $('#fp').value; S.fam.camp = $('#fc').value; S.fam.dest = $('#fd').value; S.fam.cond = $('#fh').value; S.fam.n = 40; listaFam(); };
  ['#fq', '#fp', '#fc', '#fd', '#fh'].forEach(s => $(s).addEventListener('input', upd));
  listaFam();
}
function listaFam() {
  const r = filtradas(), n = S.fam.n;
  $('#fcount').textContent = `${num(r.length)} de ${num(FAM.length)} registros`;
  $('#famList').innerHTML = r.slice(0, n).map(f => `<div class="card tap" data-act="fam" data-id="${esc(f.ID_Jefe_Hogar)}">
      <div class="row" style="justify-content:space-between;flex-wrap:nowrap"><h3 style="min-width:0">${esc(f.Nombre || '(sin nombre)')}</h3>${f.cupo ? '<span class="badge" style="background:#dff5ec;color:#0b6e4f">✔ cupo</span>' : f.reserva ? '<span class="badge" style="background:#e6eefc;color:#1d4ed8">cupo reservado</span>' : ''}</div>
      <div class="sub">${[f.runf, f.campf + (f.Sitio ? ' · sitio ' + f.Sitio : ''), esDir() ? null : f.proyLabel].filter(Boolean).map(esc).join(' · ')}</div>
      <div class="row" style="margin-top:6px">${chipDestino(f.destino)}${!f.es_hogar ? `<span class="badge">${esc(f.Tipo_Sitio)}</span>` : ''}${f.Alertas ? '<span class="badge" style="background:#fff7e0">⚠ alerta</span>' : ''}${f.excluido ? '<div class="alert" style="background:#efeafb;border-color:#7c5cbf"><b>Hábil, pero la asamblea decidió que no ingrese al proyecto.</b> Toma la salida autogestionada, igual que las familias no hábiles. Su cupo queda disponible para quien defina el comité.</div>' : ''}
    ${f.conflicto ? '<span class="badge" style="background:#fdeceb;color:#b42318">⚠ revisar: dice No pero tiene cupo</span>' : ''}</div></div>`).join('')
    + (r.length > n ? `<button class="btn sec block" data-act="mas">Ver más (${r.length - n} restantes)</button>` : '')
    + (!r.length ? '<div class="card empty">Sin resultados.</div>' : '');
}
function openFam(id) {
  const f = FAM.find(x => x.ID_Jefe_Hogar === id); if (!f) return;
  const tel = [f.Telefono_1, f.Telefono_2].filter(Boolean).map(t => `<a href="tel:${esc(String(t).replace(/[^0-9+]/g, ''))}">${esc(t)}</a>`).join(' · ');
  openSheet(`<h2>${esc(f.Nombre || '(sin nombre)')}</h2>
    <div class="row" style="margin:6px 0">${chipDestino(f.destino)}${f.cupo ? '<span class="badge" style="background:#dff5ec;color:#0b6e4f">✔ cupo en Zafarrancho</span>' : ''}${f.reserva ? '<span class="badge" style="background:#e6eefc;color:#1d4ed8">cupo reservado en Zafarrancho</span>' : ''}</div>
    <div class="note">${esc(f.ID_Jefe_Hogar)} · ${esc(f.campf)}${f.Sitio ? ' · sitio ' + esc(f.Sitio) : ''}</div>
    ${f.excluido ? '<div class="alert" style="background:#efeafb;border-color:#7c5cbf"><b>Hábil, pero la asamblea decidió que no ingrese al proyecto.</b> Toma la salida autogestionada, igual que las familias no hábiles. Su cupo queda disponible para quien defina el comité.</div>' : ''}
    ${f.conflicto ? '<div class="alert bad">⚠ <b>Revisar:</b> figura «¿Va al proyecto?» = No, pero por su subsidio aplicado o ingreso regular el cálculo le da cupo en Zafarrancho.</div>' : ''}
    ${f.Alertas ? `<div class="alert">⚠ ${esc(f.Alertas)}</div>` : ''}
    ${f.Motivo_No_Habil ? `<div class="alert bad"><b>Motivo:</b> ${esc(f.Motivo_No_Habil)}</div>` : ''}
    ${soloLec() ? '' : `<div class="row" style="margin:8px 0">${tel ? `<span class="btn sec" style="padding:10px 14px">📞 ${tel}</span>` : ''}<button class="btn sec" data-act="editfam" data-id="${esc(f.ID_Jefe_Hogar)}">✏️ Editar</button></div>`}
    <h2 class="sec">Familia</h2><div class="card">${dl([['RUN', esc(f.runf)], ['Nacionalidad', esc(f.Nacionalidad)], ['Edad', f.edad != null ? f.edad + ' años' : null], ['Estado civil', esc(f.Estado_Civil)],
      ['Integrantes del hogar', f.Integrantes_Hogar != null ? esc(f.Integrantes_Hogar) : null], ['Ocupación', esc([f.Ocupacion_Principal, f.Ocupacion_Secundaria].filter(Boolean).join(' / '))]])}</div>
    <h2 class="sec">Proyecto y embudo</h2><div class="card">${dl([['Proyecto', f.sinProy || f.otro ? '<b>' + esc(f.proyLabel) + '</b>' : esc(f.Proyecto)],
      ['Considerado en la lista de', f.sinProy && f.Proyecto !== 'Sin proyecto' && !OTROS[f.Proyecto] ? esc(f.Proyecto) : null], ['Origen', esc(f.Origen)], ['Tipo de sitio', esc(f.Tipo_Sitio)], ['En catastro', f.En_Catastro], ['Vive actualmente', f.Vive_Actualmente],
      ['Hábil', f.Habil], ['Con subsidio', f.Subsidio], ['Subsidio aplicado', f.Aplicado], ['¿Va al proyecto?', f.Va_Al_Proyecto], ['Situación calculada', esc(f.nodo)]])}</div>
    ${f.Observaciones ? `<h2 class="sec">Observaciones</h2><div class="card">${esc(f.Observaciones)}</div>` : ''}
    ${soloLec() ? (esVis() ? '' : '<p class="note">Si ves un dato incorrecto, avisa al equipo SERVIU.</p>') : `<p class="note">Fuente: ${esc(f.Fuente_Dato || '—')}. Para corregir datos, edítalos en el Excel o en la app de escritorio.</p>`}`);
}

// ---- Datos
function viewDatos() {
  if (esDir()) return viewCuenta();
  const main = $('#view');
  main.innerHTML = `<div class="card"><h3>Base de datos</h3>
    ${DB ? dl([['Archivo', esc(DB.archivo)], ['Cargado', new Date(DB.fecha).toLocaleString('es-CL')], ['Familias / sitios', num(DB.familias.length)], ['Campamentos', num(DB.campamentos.length)],
      ['Cabida Zafarrancho', num(param('Zafarrancho_Meta_Cupos', 142))], ['Cabida Quichiuto', num(param('Quichiuto_Cabida', 31))]]) : '<p class="note">Aún no hay base cargada en este dispositivo.</p>'}
    <div class="row" style="margin-top:12px"><button class="btn" data-act="cargar">📂 ${DB ? 'Cargar Excel nuevo' : 'Cargar Excel'}</button><button class="btn sec" data-act="sync">🔄 Buscar actualizaciones</button></div>
    ${DB ? '<div class="row" style="margin-top:8px"><button class="btn sec" data-act="copia">⬇ Copia .xlsx</button></div>' : ''}
    ${DB ? '<div class="row" style="margin-top:8px"><button class="btn" style="background:var(--ok)" data-act="publicar">☁️ Subir cifrado a GitHub</button><button class="btn warn" data-act="borrar">Quitar datos</button></div>' : ''}</div>
  <div class="card"><h3>☁️ Mantener todos tus dispositivos al día</h3><p class="note">1) Carga el Excel nuevo. 2) Toca «Subir cifrado a GitHub». 3) En los demás dispositivos, la app busca sola los datos nuevos al abrirse y te pide la clave una vez.</p>
    <p class="note"><b>Token de GitHub (solo en el dispositivo que sube):</b> en GitHub → tu foto → Settings → Developer settings → Personal access tokens → <i>Fine-grained tokens</i> → Generate new. Repositorio: solo <b>visualizador-tome</b>; permiso <b>Contents: Read and write</b>. Cópialo y pégalo cuando la app lo pida.</p></div>
  <div class="card"><h3>🔒 Privacidad</h3><p class="note">El Excel se lee <b>dentro de tu dispositivo</b>. Si usas la sincronización, a GitHub solo llega una versión <b>cifrada (AES-256)</b>: sin tu clave es ilegible. Los datos descifrados quedan solo en este navegador.</p></div>
  <div class="card"><h3>¿Cómo pasar el Excel al celular?</h3><p class="note">Súbelo a Drive o envíalo por correo/WhatsApp, ábrelo desde ahí y elige «Cargar base de datos». Usa siempre el archivo <b>Base_Datos_Tome.xlsx</b> más reciente de la app de escritorio.</p></div>
  <div class="card"><h3>Instalar como app</h3><p class="note">En Chrome (Android): menú ⋮ → «Instalar app» / «Añadir a pantalla de inicio». En iPhone (Safari): Compartir → «Añadir a pantalla de inicio».</p></div>
  ${typeof htmlDatosExtra === 'function' ? htmlDatosExtra() : ''}
  <p class="note" style="text-align:center">Esta versión es de consulta. La edición de datos se hace en la app de escritorio (R).</p>`;
}

// ------------------------------------------------------------------ hoja inferior
let sheetOpen = false;
function openSheet(html) {
  $('#sheetBody').innerHTML = html; $('#sheet').hidden = false; $('#backdrop').hidden = false; $('#sheet').scrollTop = 0;
  if (!sheetOpen) history.pushState({sheet: 1}, ''); sheetOpen = true;
}
function closeSheet(silent) {
  if (!sheetOpen && $('#sheet').hidden) return;
  vaciarMapasSheet(); $('#sheet').hidden = true; $('#backdrop').hidden = true;
  if (sheetOpen && !silent) { sheetOpen = false; history.back(); } else sheetOpen = false;
}
function vaciarMapasSheet() { const k = MAPS.filter(m => m._container && m._container.id === 'miniMap'); k.forEach(m => { try { m.remove(); } catch (e) {} }); MAPS = MAPS.filter(m => !k.includes(m)); }
window.addEventListener('popstate', () => { if (sheetOpen) { sheetOpen = false; vaciarMapasSheet(); $('#sheet').hidden = true; $('#backdrop').hidden = true; } });

// ------------------------------------------------------------------ eventos
document.addEventListener('click', async e => {
  const t = e.target.closest('[data-act]'); if (!t) return;
  const a = t.dataset.act, id = t.dataset.id, v = t.dataset.v;
  if (a === 'camp') openCamp(id);
  else if (a === 'fam') { const ya = sheetOpen; if (ya) { vaciarMapasSheet(); } openFam(id); }
  else if (a === 'ctab') { S.campTab = v; go('camp'); }
  else if (a === 'gest') { S.gest = v; go('camp'); }
  else if (a === 'ptab') { S.proyTab = v; go('proy'); }
  else if (a === 'cargar') $('#fileInput').click();
  else if (a === 'irdatos') { e.preventDefault(); go('datos'); }
  else if (a === 'mas') { S.fam.n += 40; listaFam(); }
  else if (a === 'verfam') { S.fam = {q: '', proy: '', camp: id, dest: '', cond: '', n: 40}; closeSheet(true); go('fam'); }
  else if (a === 'famdest') { S.fam = {q: '', proy: '', camp: '', dest: id, cond: '', n: 40}; go('fam'); }
  else if (a === 'editfam') formEditar('fam', id);
  else if (a === 'editcamp') formEditar('camp', id);
  else if (a === 'canceledit') { t.dataset.t === 'fam' ? openFam(id) : openCamp(id); }
  else if (a === 'subirpend') { if (await subirPendientes()) go(S.v, false); }
  else if (a === 'copia') descargarCopia();
  else if (a === 'sync') { const r = await sincronizar(); if (r === 'nuevo') go(S.v); else if (r === 'ok') alert('Ya tienes los datos más recientes.'); else if (r === 'sin') alert('Todavía no hay datos subidos a GitHub.'); else if (r === 'offline') alert('Sin conexión.'); }
  else if (a === 'publicar') { if (await publicar()) go('datos'); }
  else if (a === 'borrar') { if (confirm('¿Quitar los datos guardados en este dispositivo?')) { localStorage.removeItem(LS_KEY); ls(K_PW, null); DB = null; construir(); go('datos'); } }
});
document.addEventListener('submit', e => { if (e.target.id === 'fedit') { e.preventDefault(); guardarEdicion(e.target); } });
$('#tabs').addEventListener('click', e => { const b = e.target.closest('button'); if (b) go(b.dataset.v); });
$('#btnDatos').addEventListener('click', () => go('datos'));
$('#sheetClose').addEventListener('click', () => closeSheet());
$('#backdrop').addEventListener('click', () => closeSheet());
$('#fileInput').addEventListener('change', async e => {
  const file = e.target.files[0]; if (!file) return;
  if (PEND.length && !confirm(`Tienes ${PEND.length} cambio(s) sin subir que se perderán al cargar este Excel. ¿Continuar?`)) { e.target.value = ''; return; }
  try {
    const d = await leerExcel(file); DB = d; PEND = []; guardarPend(); construir();
    if (!guardarLocal()) alert('Se cargó, pero este navegador no permite guardar los datos: tendrás que cargar el archivo cada vez.');
    go(S.v === 'datos' ? 'camp' : S.v);
    if (ls(K_TOK) && confirm('Excel cargado. ¿Subirlo cifrado a GitHub para tus otros dispositivos?')) { if (await publicar()) go(S.v); }
    else alert('Excel cargado en este dispositivo. Para verlo en los demás, ve a Datos → «Subir cifrado a GitHub».');
  } catch (err) { alert('No pude leer el archivo.\n' + err.message); }
  e.target.value = '';
});

// ------------------------------------------------------------------ arranque
async function arrancar() {
  document.body.classList.remove('gate');
  ajustarTabs();
  if (!esVis()) DB = cargarLocal(); construir();
  const v = location.hash.slice(1); go(VIEWS[v] ? v : 'camp', false);
  if (esVis()) { /* sin sincronización */ }
  else if (esDir()) { if (typeof sincronizarDir === 'function') sincronizarDir().then(r => { if (r === 'nuevo') go(S.v, false); }); }
  else sincronizar().then(r => { if (r === 'nuevo') go(S.v, false); });
  if (typeof iniciarAvisos === 'function') iniciarAvisos();
}
function ajustarTabs() {
  const dir = esDir();
  const lbl = {camp: ['🏘', 'Campamentos'], proy: [dir ? '🏗' : '🏗', dir ? 'Zafarrancho' : 'Proyectos'], fam: ['👨‍👩‍👧', 'Familias'], sol: ['📨', 'Solicitudes'], datos: [dir ? '👤' : '📂', dir ? 'Cuenta' : 'Datos']};
  $$('#tabs button').forEach(b => { if (esVis()) b.hidden = (b.dataset.v === 'sol' || b.dataset.v === 'datos'); else b.hidden = false; const l = lbl[b.dataset.v]; if (l) b.innerHTML = `<i>${l[0]}</i><span>${l[1]}</span><em class="dot" hidden></em>`; });
}
(async function init() {
  try {
    const [c, p, s] = await Promise.all(['campamentos', 'cnc', 'sitios'].map(n => fetch('data/' + n + '.json').then(r => r.json())));
    BASE.camps = c; BASE.cnc = p; BASE.sitios = s;
  } catch (e) { $('#view').innerHTML = '<div class="card empty">No pude cargar los datos base. Recarga la página.</div>'; return; }
  const kv = ((location.hash.match(/^#v=([A-Za-z0-9_-]{20,})/) || [])[1]) || sessionStorage.getItem('tome_vis_k');
  if (kv && typeof entrarVisita === 'function') await entrarVisita(kv);
  else { ROL = ls('tome_rol');
  if (ROL !== 'admin' && ROL !== 'dir') { ROL = null; if (typeof mostrarGate === 'function') mostrarGate(); else { ROL = 'admin'; await arrancar(); } }
  else await arrancar(); }
  if ('serviceWorker' in navigator && /^https:|^http:\/\/localhost/.test(location.href)) navigator.serviceWorker.register('sw.js').catch(() => {});
})();
