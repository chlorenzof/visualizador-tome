'use strict';
/* Perfiles (equipo SERVIU / dirigenta), solicitudes de ingreso de familias y avisos.
   - Los datos de la dirigenta viajan en un archivo cifrado propio (datos/dirigenta.enc) con SOLO lo que ella puede ver.
   - Las solicitudes y las respuestas usan un servicio gratuito (Supabase) con sesión y reglas de acceso por usuario.
   Este archivo se carga antes de app.js: solo declara funciones; usa las de app.js cuando se ejecutan. */

const CFG = window.TOME_CFG || {};
const sbOK = () => !!(CFG.SUPABASE_URL && CFG.SUPABASE_KEY);
const K_SB = 'tome_sb', K_DIRPW = 'tome_dir_pw', K_PWDIR = 'tome_clave_dir', K_DIRMAIL = 'tome_dir_mail';
const RAW_DIR = () => `https://raw.githubusercontent.com/${REPO}/main/datos/dirigenta.enc`;
let SOL = [], SOLF = 'pendiente', LK = null, AVISO_N = null;

// ------------------------------------------------------------------ RUN
const runLimpio = r => String(r || '').replace(/[^0-9kK]/g, '').toUpperCase();
function runValido(r) {
  const t = runLimpio(r); if (t.length < 8 || t.length > 9) return false;
  const body = t.slice(0, -1), dv = t.slice(-1); let s = 0, m = 2;
  for (let i = body.length - 1; i >= 0; i--) { s += (+body[i]) * m; m = m === 7 ? 2 : m + 1; }
  const x = 11 - (s % 11); return (x === 11 ? '0' : x === 10 ? 'K' : String(x)) === dv;
}
function runFmt(r) { const t = runLimpio(r); return t.length < 2 ? t : t.slice(0, -1).replace(/\B(?=(\d{3})+(?!\d))/g, '.') + '-' + t.slice(-1); }

// ------------------------------------------------------------------ Supabase (REST sin librerías)
const sesion = () => { try { return JSON.parse(ls(K_SB) || 'null'); } catch (e) { return null; } };
async function sbAuth(grant, body) {
  let r; try { r = await fetch(`${CFG.SUPABASE_URL}/auth/v1/token?grant_type=${grant}`, {method: 'POST', headers: {apikey: CFG.SUPABASE_KEY, 'Content-Type': 'application/json'}, body: JSON.stringify(body)}); } catch (e) { const x = new Error('AUTH'); x.det = 'sin conexión con Supabase (' + e.message + ')'; throw x; }
  const j = await r.json().catch(() => ({})); if (!r.ok || !j.access_token) { const x = new Error('AUTH'); x.det = 'HTTP ' + r.status + ' · ' + (j.error_code || j.error || '') + ' · ' + (j.msg || j.error_description || j.message || ''); throw x; } return j;
}
const guardarSesion = (j, email) => { const s = {a: j.access_token, r: j.refresh_token, exp: Date.now() + (j.expires_in || 3600) * 1000 - 60000, uid: j.user && j.user.id, email}; ls(K_SB, JSON.stringify(s)); return s; };
async function sbLogin(email, pw) { try { return guardarSesion(await sbAuth('password', {email, password: pw}), email); } catch (e) { throw new Error('Supabase no aceptó el ingreso. Detalle: ' + (e.det || e.message)); } }
async function sbTok() {
  let s = sesion(); if (!s) throw new Error('SIN_SESION');
  if (Date.now() > s.exp) { try { s = guardarSesion(await sbAuth('refresh_token', {refresh_token: s.r}), s.email); } catch (e) { ls(K_SB, null); throw new Error('SIN_SESION'); } }
  return s.a;
}
async function sb(path, o = {}) {
  const t = await sbTok();
  const r = await fetch(`${CFG.SUPABASE_URL}/rest/v1/${path}`, {method: o.method || 'GET', headers: {apikey: CFG.SUPABASE_KEY, Authorization: 'Bearer ' + t, 'Content-Type': 'application/json', ...(o.prefer ? {Prefer: o.prefer} : {})}, body: o.body ? JSON.stringify(o.body) : undefined});
  const tx = await r.text(); let j = null; try { j = tx ? JSON.parse(tx) : null; } catch (e) {}
  if (!r.ok) { if (j && j.code === '23505') throw new Error('Ya hay una solicitud pendiente con ese RUN.'); throw new Error((j && j.message) || 'Error ' + r.status); }
  return j;
}
async function iniciarSesionSb(rolEsperado) {
  const r = await dlg('Iniciar sesión', rolEsperado === 'admin' ? 'Correo y clave del administrador (la creaste en Supabase).' : 'Tu correo y tu clave.',
    [{id: 'em', label: 'Correo', type: 'email', value: ls(K_DIRMAIL) || ''}, {id: 'pw', label: 'Clave', type: 'password'}], 'Entrar');
  if (!r || !r.em || !r.pw) return false;
  try {
    await sbLogin(r.em, r.pw);
    const p = await sb('perfiles?select=rol');
    if (!p || !p.length || p[0].rol !== rolEsperado) { ls(K_SB, null); throw new Error('Esta cuenta no tiene permiso para este perfil.'); }
    ls(K_DIRMAIL, r.em); return true;
  } catch (e) { alert(e.message); return false; }
}

// ------------------------------------------------------------------ pantalla de bienvenida (elegir perfil)
function mostrarGate() {
  document.body.classList.add('gate'); vaciarMapas();
  $('#titulo').textContent = 'Visor de campamentos'; $('#subtitulo').textContent = 'SERVIU Región del Biobío · Tomé';
  $('#view').innerHTML = `<div class="gatebox"><img class="gatelogo" src="logo-completo.png" alt="SERVIU Región del Biobío · Trabajando para usted">
    <h2>¿Cómo quieres ingresar?</h2>
    <button class="btn block gbtn" data-act="rol_admin">🏛 Equipo SERVIU</button>
    <button class="btn block gbtn sec" data-act="rol_dir">👥 Dirigenta de comité</button>
    <p class="note" style="text-align:center">La dirigenta ingresa con el correo y la clave que le entregó SERVIU.</p></div>`;
}
async function loginDir() {
  const r = await dlg('Ingreso de dirigenta', 'Ingresa tu correo y la clave que te entregó SERVIU.',
    [{id: 'em', label: 'Correo', type: 'email', value: ls(K_DIRMAIL) || ''}, {id: 'pw', label: 'Clave', type: 'password'}], 'Ingresar');
  if (!r || !r.em || !r.pw) return;
  try {
    const f = await fetch(RAW_DIR() + '?t=' + Date.now(), {cache: 'no-store'});
    if (!f.ok) throw new Error('Tu acceso aún no está publicado. Avisa a SERVIU.');
    let d; try { d = await descifrar(await f.json(), r.pw); } catch (e) { throw new Error('La clave no coincide con la que SERVIU publicó para tu acceso (paso de datos).'); }
    if (sbOK()) { await sbLogin(r.em, r.pw); const p = await sb('perfiles?select=rol'); if (!p || !p.length || p[0].rol !== 'dirigenta') { ls(K_SB, null); throw new Error('Esta cuenta no es de dirigenta.'); } }
    ROL = 'dir'; ls('tome_rol', 'dir'); ls(K_DIRPW, r.pw); ls(K_DIRMAIL, r.em);
    d.rev = (await (await fetch(RAW_DIR() + '?t=' + Date.now(), {cache: 'no-store'})).json()).upd; DB = d; guardarLocal();
    await arrancar();
  } catch (e) { alert(e.message === 'Clave incorrecta' ? 'Correo o clave incorrectos.' : e.message); }
}
async function sincronizarDir() {
  let env; try { const r = await fetch(RAW_DIR() + '?t=' + Date.now(), {cache: 'no-store'}); if (!r.ok) return 'sin'; env = await r.json(); } catch (e) { return 'offline'; }
  if (DB && DB.rev === env.upd) return 'ok';
  const pw = ls(K_DIRPW); if (!pw) return 'sin';
  try { const d = await descifrar(env, pw); d.rev = env.upd; DB = d; LK = null; construir(); guardarLocal(); return 'nuevo'; }
  catch (e) { toast('Tu clave cambió. Vuelve a ingresar.'); return 'error'; }
}
function cerrarPerfil(borrar) {
  if (borrar) { ls('tome_dir_datos', null); ls(K_DIRPW, null); ls(K_SB, null); }
  ls('tome_rol', null); ROL = null; DB = null; FAM = []; CAMPS = []; mostrarGate();
}

// ------------------------------------------------------------------ vista Solicitudes
async function viewSol() {
  const main = $('#view'); vaciarMapas();
  if (!sbOK()) { main.innerHTML = `<div class="card empty"><div class="big">🛠</div><h3>Solicitudes aún no disponibles</h3><p class="note">Falta conectar el servicio de solicitudes. Avisa al equipo SERVIU.</p></div>`; return; }
  if (!sesion()) { main.innerHTML = `<div class="card empty"><div class="big">🔐</div><h3>Inicia sesión</h3><p class="note">Para ${esDir() ? 'enviar y ver tus solicitudes' : 'revisar las solicitudes'} necesitas iniciar sesión.</p><button class="btn" data-act="sol_login">Iniciar sesión</button></div>`; return; }
  main.innerHTML = '<p class="note" style="text-align:center;margin-top:30px">Cargando…</p>';
  try {
    SOL = await sb('solicitudes?select=*&order=created_at.desc&limit=300') || [];
  } catch (e) {
    main.innerHTML = e.message === 'SIN_SESION' ? `<div class="card empty"><h3>Tu sesión venció</h3><button class="btn" data-act="sol_login">Iniciar sesión</button></div>` : `<div class="card empty"><h3>No pude cargar</h3><p class="note">${esc(e.message)}</p><button class="btn sec" data-act="sol_reintentar">Reintentar</button></div>`; return;
  }
  pintarSol();
  if (esDir() && SOL.some(s => !s.visto && s.estado !== 'pendiente')) { sb('rpc/marcar_vistas', {method: 'POST', body: {}}).then(() => setAviso(0)).catch(() => {}); }
}
const estadoBadge = e => e === 'aceptada' ? '<span class="badge" style="background:#dff5ec;color:#0b6e4f">✔ Aceptada</span>' : e === 'rechazada' ? '<span class="badge" style="background:#fdeceb;color:#b42318">✖ Rechazada</span>' : '<span class="badge" style="background:#fff7e0;color:#8a6100">⏳ Pendiente</span>';
const fFecha = t => t ? new Date(t).toLocaleDateString('es-CL', {day: '2-digit', month: 'short', year: 'numeric'}) : '';
function cardSol(s) {
  const admin = !esDir(), d = s.datos || {};
  return `<div class="card"><div class="row" style="justify-content:space-between;flex-wrap:nowrap"><h3 style="min-width:0">${esc((s.nombres + ' ' + s.apellidos).trim())}</h3>${estadoBadge(s.estado)}</div>
    <div class="sub">${[runFmt(s.run), s.campamento || 'Sin campamento (familia regular)', fFecha(s.created_at)].map(esc).join(' · ')}</div>
    ${admin && d.en_base ? `<div class="note" style="margin-top:4px">En la base: ${esc(d.base_nombre || '')} · ${esc(d.base_campamento || 'sin campamento')}${d.ya_inscrita ? ' · <b>ya inscrita en Zafarrancho</b>' : ''}</div>` : admin ? '<div class="note" style="margin-top:4px">No aparece en la base.</div>' : ''}
    ${s.observacion_solicitante ? `<p class="note" style="margin:6px 0 0">“${esc(s.observacion_solicitante)}”</p>` : ''}
    ${s.estado === 'rechazada' && s.observacion_respuesta ? `<div class="alert bad" style="margin:8px 0 0"><b>Observación de SERVIU:</b> ${esc(s.observacion_respuesta)}</div>` : ''}
    ${s.estado === 'aceptada' ? `<div class="note" style="margin-top:6px">Aceptada el ${esc(fFecha(s.resuelta_at))}.</div>` : ''}
    ${admin && s.estado === 'pendiente' ? `<div class="row" style="margin-top:10px"><button class="btn" style="background:var(--ok)" data-act="sol_aceptar" data-id="${s.id}">✔ Aceptar</button><button class="btn warn" data-act="sol_rechazar" data-id="${s.id}">✖ Rechazar</button></div>` : ''}</div>`;
}
function pintarSol() {
  const main = $('#view'); let h = '';
  if (esDir()) {
    h += `<button class="btn block" style="margin-bottom:12px" data-act="sol_nueva">➕ Solicitar ingreso de una familia</button><h2 class="sec">Mis solicitudes</h2>`;
    h += SOL.length ? SOL.map(cardSol).join('') : '<div class="card empty">Aún no has enviado solicitudes.</div>';
  } else {
    const n = e => SOL.filter(s => s.estado === e).length;
    h += `<div class="chips">${[['pendiente', 'Pendientes'], ['aceptada', 'Aceptadas'], ['rechazada', 'Rechazadas'], ['todas', 'Todas']].map(([k, t]) => `<button class="chip ${SOLF === k ? 'on' : ''}" data-act="sol_filtro" data-id="${k}">${t}<span class="n">${k === 'todas' ? SOL.length : n(k)}</span></button>`).join('')}</div>`;
    const l = SOL.filter(s => SOLF === 'todas' || s.estado === SOLF);
    h += l.length ? l.map(cardSol).join('') : '<div class="card empty">No hay solicitudes en esta lista.</div>';
  }
  main.innerHTML = h;
  if (typeof go === 'function') main.insertAdjacentHTML('beforeend', '<div class="pie"><img src="banner.png" alt="Trabajando para usted"></div>');
}

// ------------------------------------------------------------------ formulario de nueva solicitud (dirigenta)
function lookup() { if (!LK) LK = new Map(((DB && DB.lookup) || []).map(x => [x.r, x])); return LK; }
function partirNombre(n) { const t = String(n || '').trim().split(/\s+/); if (t.length <= 2) return [t.slice(0, 1).join(' '), t.slice(1).join(' ')]; return [t.slice(0, -2).join(' '), t.slice(-2).join(' ')]; }
function formSolicitud() {
  const camps = [...new Set(CAMPS.map(c => c.Campamento))];
  openSheet(`<h2>➕ Solicitar ingreso de una familia</h2>
    <p class="note">Si la persona es de un campamento de la comuna, sus datos aparecen solos al escribir el RUN. SERVIU revisará la solicitud y te responderá aquí.</p>
    <form id="fsol" class="fedit">
      <label>RUN<input id="sRun" name="run" inputmode="text" placeholder="12.345.678-5" autocomplete="off" required></label>
      <div id="sRunMsg"></div>
      <label>Nombres<input name="nombres" required></label>
      <label>Apellidos<input name="apellidos" required></label>
      <label>Campamento<select name="campamento"><option value="">Selecciona…</option>${camps.map(c => `<option>${esc(c)}</option>`).join('')}<option value="__REG__">No pertenece a un campamento (familia regular)</option></select></label>
      <label>Comentario para SERVIU (opcional)<textarea name="obs" rows="3"></textarea></label>
      <div class="row" style="margin:14px 0 30px"><button class="btn" id="sEnviar" type="submit">📨 Enviar solicitud</button><button class="btn sec" type="button" data-act="sol_cancelar">Cancelar</button></div>
    </form>`);
}
function validarRun(inp) {
  const f = $('#fsol'); if (!f) return;
  const v = runFmt(inp.value); inp.value = v; const msg = $('#sRunMsg'), btn = $('#sEnviar'); const t = runLimpio(v);
  btn.disabled = false; msg.innerHTML = '';
  if (t.length < 8) return;
  if (!runValido(v)) { msg.innerHTML = '<div class="alert bad">❌ El RUN no es válido. Revisa el dígito verificador.</div>'; btn.disabled = true; return; }
  const x = lookup().get(t);
  if (x) {
    const [n, a] = partirNombre(x.n); f.nombres.value = n; f.apellidos.value = a;
    f.campamento.value = x.c && [...f.campamento.options].some(o => o.value === x.c) ? x.c : (x.c ? '' : '__REG__');
    if (x.z) { msg.innerHTML = `<div class="alert bad">⚠ <b>${esc(x.n)}</b> ya está inscrita/o en el proyecto Zafarrancho${x.c ? ' (' + esc(x.c) + ')' : ''}. No hace falta solicitarla.</div>`; btn.disabled = true; }
    else msg.innerHTML = `<div class="alert" style="background:#e8f5f1;border-color:var(--teal)">✔ Encontrada/o en la base de la comuna: <b>${esc(x.n)}</b>${x.c ? ' · ' + esc(x.c) : ' · familia regular'}. Se completaron sus datos.</div>`;
  } else msg.innerHTML = '<div class="alert">No aparece en la base de campamentos de la comuna. Completa sus datos manualmente.</div>';
}
async function enviarSolicitud(form) {
  const t = runLimpio(form.run.value); if (!runValido(form.run.value)) { alert('El RUN no es válido.'); return; }
  const camp = form.campamento.value; if (!camp) { alert('Selecciona el campamento.'); return; }
  const x = lookup().get(t), btn = $('#sEnviar'); btn.disabled = true; btn.textContent = 'Enviando…';
  try {
    await sb('solicitudes', {method: 'POST', prefer: 'return=minimal', body: {run: runFmt(t), nombres: form.nombres.value.trim(), apellidos: form.apellidos.value.trim(), campamento: camp === '__REG__' ? null : camp, comite: 'Los Pinos', observacion_solicitante: form.obs.value.trim() || null,
      datos: {en_base: !!x, base_nombre: x ? x.n : null, base_campamento: x ? x.c : null, ya_inscrita: !!(x && x.z)}}});
    closeSheet(true); toast('✔ Solicitud enviada. SERVIU te responderá aquí.'); viewSol();
  } catch (e) { alert(e.message === 'SIN_SESION' ? 'Tu sesión venció. Entra de nuevo en Solicitudes.' : 'No se pudo enviar.\n' + e.message); btn.disabled = false; btn.textContent = '📨 Enviar solicitud'; }
}

// ------------------------------------------------------------------ equipo SERVIU: aceptar / rechazar
async function aceptarSol(id) {
  const s = SOL.find(x => String(x.id) === String(id)); if (!s) return;
  const key = runLimpio(s.run), f = DB && DB.familias.find(x => runLimpio(x.RUN) === key);
  const que = !DB ? 'No tienes la base cargada: solo se marcará como aceptada.' : f ? `Ya está en tu base (${f.Nombre}). Se pasará a proyecto Zafarrancho.` : 'No está en tu base. Se agregará como familia nueva del proyecto Zafarrancho.';
  if (!confirm(`¿Aceptar la solicitud de ${s.nombres} ${s.apellidos}?\n\n${que}`)) return;
  try {
    await sb('solicitudes?id=eq.' + s.id, {method: 'PATCH', prefer: 'return=minimal', body: {estado: 'aceptada', resuelta_at: new Date().toISOString(), visto: false}});
    if (DB) {
      const ts = new Date().toISOString();
      const e = f ? {t: 'fam', id: f.ID_Jefe_Hogar, c: {Proyecto: 'Zafarrancho'}, ts}
        : {t: 'fam', id: 'SOL-' + s.id, nuevo: true, ts, c: {Proyecto: 'Zafarrancho', Origen: s.campamento ? 'Campamento' : 'Regular', Nombre: (s.nombres + ' ' + s.apellidos).trim(), RUN: s.run, Campamento: s.campamento || null, Comuna: 'Tomé', Fuente_Dato: 'Solicitud comité Los Pinos ' + fFecha(s.created_at)}};
      aplicarEdicion(DB, e); PEND.push(e); guardarPend(); guardarLocal(); construir();
      if (ls(K_TOK) && ls(K_PW)) { try { await subirEdiciones(ls(K_PW), ls(K_TOK)); } catch (er) { toast('Aceptada. Falta subir el cambio a la base.'); } }
      else toast('Aceptada. Sube el cambio a la base (aviso en la parte de arriba).');
    } else toast('Solicitud aceptada.');
    viewSol(); refrescarAviso();
  } catch (e) { alert('No se pudo aceptar.\n' + e.message); }
}
async function rechazarSol(id) {
  const s = SOL.find(x => String(x.id) === String(id)); if (!s) return;
  const r = await dlg('Rechazar solicitud', `Escribe la observación que verá la dirigenta (${esc(s.nombres + ' ' + s.apellidos)}).`, [{id: 'obs', label: 'Observación', type: 'area'}], 'Rechazar y enviar');
  if (!r) return; if (!r.obs) { alert('Escribe una observación para explicar el rechazo.'); return; }
  try { await sb('solicitudes?id=eq.' + s.id, {method: 'PATCH', prefer: 'return=minimal', body: {estado: 'rechazada', observacion_respuesta: r.obs, resuelta_at: new Date().toISOString(), visto: false}}); toast('Solicitud rechazada'); viewSol(); refrescarAviso(); }
  catch (e) { alert('No se pudo rechazar.\n' + e.message); }
}

// ------------------------------------------------------------------ acceso de la dirigenta (publicación cifrada)
const CAMPOS_FAM_DIR = ['ID_Jefe_Hogar', 'Proyecto', 'Origen', 'Nombre', 'RUN', 'Campamento', 'Comuna', 'Sitio', 'Tipo_Sitio', 'En_Catastro', 'Vive_Actualmente', 'Habil', 'Subsidio', 'Aplicado', 'Va_Al_Proyecto'];
const CAMPOS_CAMP_DIR = ['Campamento', 'Nombre_CNC', 'Folio', 'Comuna', 'Estado_CNC', 'Ingreso_CNC', 'Hogares_Catastro', 'Hogares_Censo', 'Superficie_ha', 'Estrategia_CNC', 'Propiedad', 'Proyecto', 'Situacion'];
const pick = (o, ks) => { const r = {}; ks.forEach(k => { if (o[k] != null) r[k] = o[k]; }); return r; };
function armarPerfilDir() {
  return {
    familias: DB.familias.filter(f => f.Proyecto === 'Zafarrancho').map(f => pick(f, CAMPOS_FAM_DIR)),
    campamentos: DB.campamentos.map(c => pick(c, CAMPOS_CAMP_DIR)),
    params: {Zafarrancho_Meta_Cupos: DB.params && DB.params.Zafarrancho_Meta_Cupos, Zafarrancho_Pct_Meta_Campamentos: DB.params && DB.params.Zafarrancho_Pct_Meta_Campamentos},
    lookup: DB.familias.filter(f => runLimpio(f.RUN).length >= 8).map(f => ({r: runLimpio(f.RUN), n: f.Nombre, c: f.Campamento || null, z: f.Proyecto === 'Zafarrancho'})),
    archivo: 'Perfil dirigenta', fecha: new Date().toISOString()};
}
async function ghPutArchivo(ruta, env, tok, msg) {
  const H = {Authorization: 'Bearer ' + tok, Accept: 'application/vnd.github+json'}, api = `https://api.github.com/repos/${REPO}/contents/${ruta}`;
  for (let i = 0; i < 3; i++) {
    let sha; const g = await fetch(api + '?ref=main&t=' + Date.now(), {headers: H});
    if (g.status === 200) sha = (await g.json()).sha; else if (g.status !== 404) throw new Error(g.status === 401 || g.status === 403 ? 'El token no tiene permiso (Contents: lectura y escritura).' : 'GitHub respondió ' + g.status);
    const p = await fetch(api, {method: 'PUT', headers: {...H, 'Content-Type': 'application/json'}, body: JSON.stringify({message: msg, content: btoa(JSON.stringify(env)), branch: 'main', ...(sha ? {sha} : {})})});
    if (p.ok) return true; if (p.status !== 409 && p.status !== 422) throw new Error('GitHub respondió ' + p.status);
  }
  throw new Error('Conflicto al subir; reintenta.');
}
async function publicarPerfil(opt = {}) {
  if (!DB) { alert('Primero carga la base de datos.'); return false; }
  let pw = ls(K_PWDIR), tok = ls(K_TOK);
  if (!pw || !tok || opt.preguntar) {
    const campos = [{id: 'pw', label: 'Clave de la dirigenta (mínimo 10 caracteres)', type: 'password', value: pw || ''}];
    if (!pw) campos.push({id: 'pw2', label: 'Repite la clave', type: 'password'});
    campos.push({id: 'tok', label: 'Token de GitHub', type: 'password', value: tok || ''});
    const r = await dlg('Acceso de la dirigenta', 'Se cifra con esta clave un archivo que contiene <b>solo</b> lo que ella puede ver. <b>Esta misma clave debe ser la clave de su cuenta en Supabase.</b>', campos, 'Cifrar y subir');
    if (!r) return false;
    if (r.pw.length < 10) { alert('La clave debe tener al menos 10 caracteres.'); return false; }
    if (!pw && r.pw !== r.pw2) { alert('Las claves no coinciden.'); return false; }
    if (!r.tok) { alert('Falta el token de GitHub.'); return false; }
    pw = r.pw; tok = r.tok; ls(K_PWDIR, pw); ls(K_TOK, tok);
  }
  try { await ghPutArchivo('datos/dirigenta.enc', await cifrar(armarPerfilDir(), pw), tok, 'Actualizar acceso de la dirigenta'); return true; }
  catch (e) { if (!opt.silent) alert('No se pudo subir.\n' + e.message); return false; }
}
function postSubida() { if (!esDir() && ls(K_PWDIR) && ls(K_TOK)) publicarPerfil({silent: true}).then(ok => { if (ok) toast('Acceso de la dirigenta actualizado'); }); }

function htmlDatosExtra() {
  const s = sesion();
  return `<div class="card"><h3>👥 Perfil de dirigenta</h3><p class="note">La dirigenta de Los Pinos ve campamentos, Zafarrancho y las familias inscritas (nombre, RUN y estado), y puede solicitar nuevos ingresos. Su acceso es un archivo cifrado aparte: no puede abrir tu base completa.</p>
      <div class="row"><button class="btn" data-act="sol_pubperfil">Actualizar acceso de la dirigenta</button></div>
      <p class="note" style="margin-top:8px">${sbOK() ? 'Solicitudes: ' + (s ? 'sesión iniciada como ' + esc(s.email || '') : 'sin sesión (entra en la pestaña Solicitudes)') : 'Solicitudes: servicio aún no conectado.'}</p>
      ${s ? '<div class="row"><button class="btn sec" data-act="sol_logout">Cerrar sesión de solicitudes</button></div>' : ''}</div>
    <div class="card"><h3>👔 Enlace de visita (jefaturas)</h3><p class="note">Genera un enlace secreto de solo lectura: no pide cuenta ni clave. Muestra campamentos, proyectos y familias (nombre y RUN), <b>sin teléfonos ni observaciones</b>, y deja de funcionar a la hora que elijas (el archivo se borra solo).</p>
      <div class="row"><button class="btn" data-act="sol_visgen">Generar enlace de visita</button><button class="btn sec" data-act="sol_viscerrar">Cerrar acceso ahora</button></div></div>
    <div class="card"><h3>Cambiar de perfil</h3><div class="row"><button class="btn sec" data-act="rol_cambiar">Volver a la pantalla de inicio</button></div></div>`;
}
function viewCuenta() {
  const main = $('#view'), s = sesion();
  main.innerHTML = `<div class="card"><h3>Comité Los Pinos · Proyecto Zafarrancho</h3>${dl([['Sesión', esc(s ? s.email : ls(K_DIRMAIL))], ['Datos actualizados', DB && DB.fecha ? esc(new Date(DB.fecha).toLocaleString('es-CL')) : null]])}
      <div class="row" style="margin-top:12px"><button class="btn sec" data-act="sol_buscar">🔄 Buscar actualizaciones</button><button class="btn warn" data-act="dir_salir">Cerrar sesión</button></div></div>
    <div class="card"><h3>🔒 Tus datos</h3><p class="note">Solo ves a las familias inscritas en Zafarrancho. Son datos personales: úsalos solo para el trabajo del comité y no los compartas.</p></div>
    <img class="gatelogo" style="max-width:340px;margin:14px auto;display:block" src="logo-completo.png" alt="SERVIU Región del Biobío">`;
}

// ------------------------------------------------------------------ avisos (distintivo en la pestaña + aviso al abrir)
function setAviso(n) {
  const d = $('#tabs button[data-v=sol] .dot'); if (!d) return;
  d.hidden = !n; d.textContent = n > 9 ? '9+' : n;
}
async function refrescarAviso() {
  if (!sbOK() || !sesion() || document.body.classList.contains('gate')) { setAviso(0); return; }
  try {
    const q = esDir() ? 'solicitudes?select=id&visto=eq.false&estado=neq.pendiente' : 'solicitudes?select=id&estado=eq.pendiente';
    const n = ((await sb(q)) || []).length; setAviso(n);
    if (AVISO_N !== null && n > AVISO_N) toast(esDir() ? '📨 Tienes una respuesta nueva a tu solicitud' : '📨 Hay una nueva solicitud pendiente');
    else if (AVISO_N === null && n) toast(esDir() ? `📨 Tienes ${n} respuesta(s) nueva(s)` : `📨 ${n} solicitud(es) pendiente(s)`);
    AVISO_N = n;
  } catch (e) {}
}
function iniciarAvisos() { if (esVis()) return; AVISO_N = null; refrescarAviso(); clearInterval(window._avisoT); window._avisoT = setInterval(refrescarAviso, 90000); }

// ------------------------------------------------------------------ eventos
document.addEventListener('click', async e => {
  const t = e.target.closest('[data-act]'); if (!t || !t.dataset.act.startsWith('sol_') && !t.dataset.act.startsWith('rol_') && t.dataset.act !== 'dir_salir') return;
  const a = t.dataset.act, id = t.dataset.id;
  if (a === 'rol_admin') { ls('tome_rol', 'admin'); ROL = 'admin'; await arrancar(); }
  else if (a === 'rol_dir') loginDir();
  else if (a === 'rol_cambiar') cerrarPerfil(false);
  else if (a === 'dir_salir') { if (confirm('¿Cerrar sesión? Se borrarán los datos de este dispositivo.')) cerrarPerfil(true); }
  else if (a === 'sol_login') { if (await iniciarSesionSb(esDir() ? 'dirigenta' : 'admin')) { viewSol(); iniciarAvisos(); } }
  else if (a === 'sol_logout') { ls(K_SB, null); go('datos', false); }
  else if (a === 'sol_reintentar') viewSol();
  else if (a === 'sol_filtro') { SOLF = id; pintarSol(); }
  else if (a === 'sol_nueva') formSolicitud();
  else if (a === 'sol_cancelar') closeSheet();
  else if (a === 'sol_aceptar') aceptarSol(id);
  else if (a === 'sol_rechazar') rechazarSol(id);
  else if (a === 'sol_pubperfil') { if (await publicarPerfil({preguntar: !ls(K_PWDIR) || !ls(K_TOK)})) toast('✔ Acceso de la dirigenta actualizado'); }
  else if (a === 'sol_visgen') generarVisita();
  else if (a === 'sol_viscerrar') cerrarVisita();
  else if (a === 'sol_buscar') { const r = await sincronizarDir(); if (r === 'nuevo') { go('datos', false); toast('Datos actualizados'); } else if (r === 'ok') toast('Ya tienes los datos más recientes'); else toast('No se pudo buscar'); }
});
document.addEventListener('input', e => { if (e.target.id === 'sRun') validarRun(e.target); });
document.addEventListener('submit', e => { if (e.target.id === 'fsol') { e.preventDefault(); enviarSolicitud(e.target); } });


// ------------------------------------------------------------------ enlace de visita (solo lectura, vence solo)
const RAW_VIS = () => `https://raw.githubusercontent.com/${REPO}/main/datos/visita.enc`;
const b64u = u8 => btoa(String.fromCharCode(...u8)).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
function visVencida(msg) {
  ROL = null; DB = null; FAM = []; CAMPS = []; sessionStorage.removeItem('tome_vis_k'); clearInterval(window._visT);
  document.body.classList.add('gate'); $$('#tabs button').forEach(b => b.hidden = true);
  $('#titulo').textContent = 'Visor de campamentos'; $('#subtitulo').textContent = 'SERVIU Región del Biobío · Tomé';
  $('#view').innerHTML = `<div class="gatebox"><img class="gatelogo" src="logo-completo.png" alt="SERVIU Región del Biobío"><div class="card empty"><div class="big">⏳</div><h3>${esc(msg || 'Este enlace ya no está disponible')}</h3><p class="note">Pide un enlace nuevo al equipo SERVIU.</p></div></div>`;
}
async function entrarVisita(k) {
  try {
    history.replaceState(null, '', location.pathname + '#camp');
    const f = await fetch(RAW_VIS() + '?t=' + Date.now(), {cache: 'no-store'});
    if (!f.ok) return visVencida('Este enlace venció o fue cerrado');
    let d; try { d = await descifrar(await f.json(), k); } catch (e) { return visVencida('Enlace no válido'); }
    if (!d.vence || Date.now() > new Date(d.vence).getTime()) return visVencida('Este enlace venció');
    sessionStorage.setItem('tome_vis_k', k);
    ROL = 'vis'; DB = d; window._visVence = new Date(d.vence).getTime();
    clearInterval(window._visT); window._visT = setInterval(() => { if (Date.now() > window._visVence) visVencida('Este enlace venció'); }, 30000);
    await arrancar();
  } catch (e) { visVencida('No se pudo abrir el enlace. Revisa tu conexión.'); }
}
function datosVisita() {
  const quitar = (o, ks) => { const r = {...o}; ks.forEach(k => delete r[k]); return r; };
  return {...DB, familias: DB.familias.map(f => quitar(f, ['Telefono_1', 'Telefono_2', 'Observaciones'])), campamentos: DB.campamentos.map(c => quitar(c, ['Observaciones'])), rev: undefined, archivo: 'Vista de visita', fecha: new Date().toISOString()};
}
async function ghDelArchivo(ruta, tok, msg) {
  const H = {Authorization: 'Bearer ' + tok, Accept: 'application/vnd.github+json'}, api = `https://api.github.com/repos/${REPO}/contents/${ruta}`;
  const g = await fetch(api + '?ref=main&t=' + Date.now(), {headers: H});
  if (g.status === 404) return false;
  if (!g.ok) throw new Error(g.status === 401 || g.status === 403 ? 'El token no tiene permiso (Contents: lectura y escritura).' : 'GitHub respondió ' + g.status);
  const p = await fetch(api, {method: 'DELETE', headers: {...H, 'Content-Type': 'application/json'}, body: JSON.stringify({message: msg, sha: (await g.json()).sha, branch: 'main'})});
  if (!p.ok) throw new Error('GitHub respondió ' + p.status); return true;
}
async function generarVisita() {
  if (!DB) { alert('Primero carga la base de datos.'); return; }
  const m = new Date(); m.setDate(m.getDate() + 1); m.setHours(23, 59, 0, 0);
  const loc = new Date(m.getTime() - m.getTimezoneOffset() * 60000).toISOString().slice(0, 16);
  const tok0 = ls(K_TOK);
  const campos = [{id: 'vence', label: 'El enlace funciona hasta', type: 'datetime-local', value: loc}];
  if (!tok0) campos.push({id: 'tok', label: 'Token de GitHub', type: 'password'});
  const r = await dlg('Enlace de visita', 'Se publica una copia <b>cifrada y de solo lectura</b> (sin teléfonos ni observaciones). Cualquiera que tenga el enlace puede verla hasta que venza.', campos, 'Generar enlace');
  if (!r || !r.vence) return;
  const tok = tok0 || r.tok; if (!tok) { alert('Falta el token de GitHub.'); return; }
  const vence = new Date(r.vence);
  if (!(vence.getTime() > Date.now() + 60000)) { alert('La fecha de vencimiento debe ser futura.'); return; }
  if (vence.getTime() > Date.now() + 8 * 864e5) { alert('Por seguridad, el máximo es 8 días.'); return; }
  try {
    ls(K_TOK, tok);
    const k = b64u(crypto.getRandomValues(new Uint8Array(24)));
    const d = datosVisita(); d.vence = vence.toISOString();
    const env = await cifrar(d, k); env.vence = d.vence;
    await ghPutArchivo('datos/visita.enc', env, tok, 'Enlace de visita');
    const link = location.origin + location.pathname.replace(/index\.html$/, '') + '#v=' + k;
    try { await navigator.clipboard.writeText(link); } catch (e) {}
    await dlg('Enlace listo', `Copiado al portapapeles. Funciona hasta el <b>${esc(vence.toLocaleString('es-CL'))}</b>. Tarda 1–2 minutos en estar disponible. Envíalo solo a quienes deban verlo.`, [{id: 'l', label: 'Enlace', type: 'text', value: link}], 'Listo');
  } catch (e) { alert('No se pudo generar.\n' + e.message); }
}
async function cerrarVisita() {
  const tok = ls(K_TOK); if (!tok) { alert('Falta el token de GitHub (se guarda al subir datos).'); return; }
  if (!confirm('¿Cerrar el acceso de visita ahora? El enlace dejará de funcionar.')) return;
  try { toast(await ghDelArchivo('datos/visita.enc', tok, 'Cerrar enlace de visita') ? '✔ Acceso de visita cerrado' : 'No había un enlace activo'); }
  catch (e) { alert('No se pudo cerrar.\n' + e.message); }
}
