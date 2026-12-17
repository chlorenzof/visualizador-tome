#!/usr/bin/env python3
"""Genera web/data/*.json (solo información pública: polígonos CNC, sitios y datos CNC de los campamentos).
NO incluye familias ni decisiones de gestión: esos datos se cargan desde el Excel en el propio dispositivo."""
import json, re, zipfile, unicodedata
import xml.etree.ElementTree as ET
import openpyxl

def strip(s): return unicodedata.normalize('NFKD', s).encode('ascii','ignore').decode().lower()
MAPA = [('guajardo','Pasaje Guajardo'),('quichiuto','Caleta Quichiuto'),('madesal','Madesal'),('tunel','El Túnel'),
        ('iglesia','La Iglesia'),('samaritan','Samaritano'),('pinos','Los Pinos'),('laurelia','Comunidad Laurelia Arcoiris')]
NS={'k':'http://www.opengis.net/kml/2.2'}

def coords(txt):
    out=[]
    for p in txt.split():
        a=p.split(',')
        if len(a)>=2: out.append([round(float(a[1]),7), round(float(a[0]),7)])
    return out

def poligonos(kml_text, camp):
    root=ET.fromstring(kml_text.encode('utf8') if isinstance(kml_text,str) else kml_text)
    pols=[]; notas={}
    for pm in root.findall('.//{*}Placemark'):
        nm=(pm.findtext('{*}name') or '').strip()
        poly=pm.find('.//{*}Polygon//{*}coordinates')
        pt=pm.find('{*}Point')
        if poly is not None:
            m=re.search(r'(\d+)',nm); sitio=m.group(1) if m else nm
            pols.append({'Campamento':camp,'Sitio':sitio,'Etiqueta':nm,'Nota':None,'coords':coords(poly.text)})
        elif pt is not None:
            m=re.match(r'\s*(\d+)\s*(.*)',nm)
            if m and m.group(2).strip(): notas[m.group(1)]=m.group(2).strip()
    for p in pols:
        if p['Sitio'] in notas: p['Nota']=notas[p['Sitio']]
    return pols

sitios=[]
z=zipfile.ZipFile('mapas/Pasaje_Guajardo.kmz'); kml=z.read([n for n in z.namelist() if n.endswith('.kml')][0]).decode('utf8')
sitios+=poligonos(kml,'Pasaje Guajardo')
sitios+=poligonos(open('mapas/Estacion_Caleta_Quichiuto.kml',encoding='utf8').read(),'Caleta Quichiuto')
json.dump(sitios,open('web/data/sitios.json','w',encoding='utf8'),ensure_ascii=False,separators=(',',':'))

# polígonos CNC de Tomé (sin La Greda) + datos públicos del CNC
g=json.load(open('mapas/CNC_Campamentos_Tome.geojson',encoding='utf8'))
CLAVE={'811108':'Caleta Quichiuto','811114':'Samaritano','811123':'Comunidad Laurelia Arcoiris'}
cnc=[]; camps=[]
wb=openpyxl.load_workbook('plantilla/Base_Datos_Tome.xlsx'); ws=wb['Campamentos']; h=[c.value for c in ws[1]]
base={str(r[h.index('Folio')]):dict(zip(h,r)) for r in ws.iter_rows(min_row=2,values_only=True) if r[0]}
for f in g['features']:
    folio=str(int(f['properties']['FOLIO']))
    if folio not in base: continue
    ring=[[round(lat,7),round(lon,7)] for lon,lat in f['geometry']['coordinates'][0]]
    cnc.append({'Folio':folio,'coords':ring})
for folio,b in base.items():
    camps.append({k:(v if v is not None else None) for k,v in b.items() if k in
        ['Campamento','Nombre_CNC','Folio','Comuna','Estado_CNC','Ingreso_CNC','Hogares_Catastro','Hogares_Censo','Superficie_ha','Estrategia_CNC','Propiedad','Propietario','Lat','Lon']})
    camps[-1]['Folio']=str(camps[-1]['Folio'])
json.dump(cnc,open('web/data/cnc.json','w',encoding='utf8'),ensure_ascii=False,separators=(',',':'))
json.dump(camps,open('web/data/campamentos.json','w',encoding='utf8'),ensure_ascii=False,indent=0)
print(len(sitios),'sitios',len(cnc),'poligonos CNC',len(camps),'campamentos')
