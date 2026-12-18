-- Solicitudes de ingreso (dirigenta -> equipo SERVIU). Ejecutar en Supabase: SQL Editor -> New query -> Run.
-- ANTES: Authentication -> Users -> "Add user" (2 usuarios: admin y dirigenta, con "Auto Confirm User").
-- Cambia los dos correos de abajo por los reales.

create table if not exists perfiles (
  user_id uuid primary key references auth.users(id) on delete cascade,
  rol text not null check (rol in ('admin','dirigenta'))
);

create table if not exists solicitudes (
  id bigint generated always as identity primary key,
  created_at timestamptz not null default now(),
  solicitante uuid not null default auth.uid(),
  run text not null,
  nombres text not null,
  apellidos text not null,
  campamento text,
  comite text not null default 'Los Pinos',
  observacion_solicitante text,
  estado text not null default 'pendiente' check (estado in ('pendiente','aceptada','rechazada')),
  observacion_respuesta text,
  resuelta_at timestamptz,
  visto boolean not null default true,
  datos jsonb
);
create unique index if not exists solicitudes_run_pendiente on solicitudes(run) where estado='pendiente';

create or replace function es_admin() returns boolean
language sql security definer set search_path = public stable
as $$ select exists(select 1 from perfiles where user_id = auth.uid() and rol = 'admin') $$;

alter table perfiles enable row level security;
alter table solicitudes enable row level security;

drop policy if exists perfil_propio on perfiles;
create policy perfil_propio on perfiles for select using (user_id = auth.uid());

drop policy if exists sol_insert on solicitudes;
create policy sol_insert on solicitudes for insert
  with check (solicitante = auth.uid() and estado = 'pendiente');

drop policy if exists sol_select on solicitudes;
create policy sol_select on solicitudes for select
  using (solicitante = auth.uid() or es_admin());

drop policy if exists sol_update on solicitudes;
create policy sol_update on solicitudes for update
  using (es_admin()) with check (es_admin());

-- La dirigenta solo puede marcar como vistas SUS respuestas.
-- (si la API no concede permisos automáticamente) ver grants más abajo
create or replace function marcar_vistas() returns void
language sql security definer set search_path = public
as $$ update solicitudes set visto = true where solicitante = auth.uid() and not visto $$;
revoke all on function marcar_vistas() from public, anon;
grant execute on function marcar_vistas() to authenticated;

grant select on perfiles to authenticated;
grant select, insert, update on solicitudes to authenticated;

-- Asignar roles por correo (CAMBIAR los correos):
insert into perfiles(user_id, rol)
  select id, 'admin' from auth.users where email = 'ADMIN@correo.cl'
  on conflict (user_id) do update set rol = 'admin';
insert into perfiles(user_id, rol)
  select id, 'dirigenta' from auth.users where email = 'DIRIGENTA@correo.cl'
  on conflict (user_id) do update set rol = 'dirigenta';
