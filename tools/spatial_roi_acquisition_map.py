"""Read original imzML coordinate/spectrum identities only; no intensity extraction."""
import argparse, csv, hashlib, json, pathlib, uuid, xml.etree.ElementTree as ET
NS='{http://psi.hupo.org/ms/mzml}'
def sha(path):
    h=hashlib.sha256()
    with open(path,'rb') as f:
        for b in iter(lambda:f.read(8388608),b''): h.update(b)
    return h.hexdigest()
def export_map(imzml, ibd, acquisition_id, output):
    if pathlib.Path(output).exists(): raise ValueError('Refusing to overwrite')
    if not pathlib.Path(ibd).is_file(): raise ValueError('IBD required')
    rows=[]; seen=set(); seen_ids=set(); source_uuid=None; geometry={}
    for _,node in ET.iterparse(imzml,events=('end',)):
        if node.tag==NS+'fileContent':
            u=next((v.get('value') for v in node.findall(NS+'cvParam') if v.get('accession')=='IMS:1000080'),None)
            if u:
                source_uuid=uuid.UUID(u.strip('{}'))
                with open(ibd,'rb') as binary:
                    if binary.read(16)!=source_uuid.bytes: raise ValueError('imzML/IBD UUID mismatch')
        if node.tag==NS+'scanSettings':
            for v in node.findall(NS+'cvParam'):
                if v.get('accession') in ('IMS:1000046','IMS:1000047') and v.get('unitName')=='micrometer':
                    key='pixel_step_x_um' if v.get('accession')=='IMS:1000046' else 'pixel_step_y_um'
                    value=float(v.get('value'))
                    if value<=0: raise ValueError('Invalid physical pixel size')
                    if key in geometry and geometry[key]!=value: raise ValueError('Variable acquisition step requires an explicit per-run geometry map')
                    geometry[key]=value
        if node.tag!=NS+'spectrum': continue
        attrs={v.get('accession'):v.get('value') for v in node.findall('.//'+NS+'cvParam')}
        def coord(accession,default=None):
            v=attrs.get(accession,default)
            if v is None or float(v)!=int(float(v)): raise ValueError('Missing/noninteger acquisition coordinate')
            return int(float(v))
        xyz=(coord('IMS:1000050'),coord('IMS:1000051'),coord('IMS:1000052',1))
        if xyz in seen: raise ValueError('Duplicate acquisition coordinate')
        seen.add(xyz)
        if not node.get('id'): raise ValueError('Missing spectrum ID')
        if node.get('id') in seen_ids: raise ValueError('Duplicate spectrum ID')
        seen_ids.add(node.get('id'))
        rows.append((acquisition_id,len(rows),node.get('id'),*xyz)); node.clear()
    if not rows: raise ValueError('No acquired spectra')
    if source_uuid is None: raise ValueError('Missing imzML binary-pair UUID; cannot verify acquisition pair')
    with open(output,'w',newline='',encoding='utf-8') as f:
        w=csv.writer(f); w.writerow(['acquisition_id','spectrum_index_0based','spectrum_id','x','y','z']); w.writerows(rows)
    meta={'schema_version':'1.0.0','imzml_sha256':sha(imzml),'ibd_sha256':sha(ibd),'pair_uuid':str(source_uuid),'scope':'coordinate map only; no spectra extracted','z_policy':'original z, or explicit single-plane1 when absent','acquisition_id':acquisition_id,**geometry}
    pathlib.Path(str(output)+'.source.json').write_text(json.dumps(meta,indent=2))
if __name__=='__main__':
    p=argparse.ArgumentParser();p.add_argument('--imzml',required=True);p.add_argument('--ibd',required=True);p.add_argument('--acquisition-id',required=True);p.add_argument('--output',required=True);a=p.parse_args();export_map(a.imzml,a.ibd,a.acquisition_id,a.output)
