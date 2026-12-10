"""Full-spectrum TIC + summed centroid-window extraction. Standalone, read-only imzML/IBD inputs.
Usage: python targeted_tic.py --config ../02_configuration/validation_config.json --mode POS --set core --output result.npz
No mass-range filtering, rebinning, smoothing, masks, imputation or target-dependent normalization.
"""
from pathlib import Path
import argparse,csv,json,math,time,hashlib
from lxml import etree
import numpy as np
import psutil
NS='{http://psi.hupo.org/ms/mzml}'
def spectra(imzml,ibd):
 data=np.memmap(ibd,dtype=np.uint8,mode='r');groups={}
 for _,node in etree.iterparse(str(imzml),events=('end',),tag=[NS+'fileContent',NS+'referenceableParamGroup',NS+'spectrum']):
  if node.tag==NS+'fileContent':
   flags={c.get('name') for c in node.findall(NS+'cvParam')}
   if 'centroid spectrum' not in flags:raise ValueError('This implementation requires original centroid imzML, not profile spectra')
   continue
  if node.tag==NS+'referenceableParamGroup':groups[node.get('id')]={c.get('name'):c.get('value','') for c in node.findall(NS+'cvParam')};continue
  attrs={c.get('name'):c.get('value','') for c in node.findall('.//'+NS+'cvParam')};arr={};error=None
  for ar in node.findall('.//'+NS+'binaryDataArray'):
   v={}
   for ref in ar.findall(NS+'referenceableParamGroupRef'):v.update(groups[ref.get('ref')])
   v.update({c.get('name'):c.get('value','') for c in ar.findall(NS+'cvParam')})
   if 'no compression' not in v and any('compression' in k and k!='no compression' for k in v):raise ValueError('Compressed arrays require an explicit supported decoder')
   dt='<f8' if '64-bit float' in v else '<f4' if '32-bit float' in v else None
   if dt is None:raise ValueError('Unsupported binary dtype')
   n=int(v['external array length']);off=int(v['external offset']);size=np.dtype(dt).itemsize*n
   if off<16 or off+size>len(data):raise ValueError('External binary array out of bounds')
   arr['mz' if 'm/z array' in v else 'intensity']=np.ndarray((n,),dtype=dt,buffer=data,offset=off)
  yield node.get('id'),tuple(int(attrs.get('position '+k,1)) for k in ('x','y','z')),arr.get('mz'),arr.get('intensity')
  node.clear()
  while node.getprevious() is not None:del node.getparent()[0]
def measure(mz,intensity,targets,ppm=10):
 raw=np.full(len(targets),np.nan);norm=raw.copy();count=np.full(len(targets),-1,dtype=np.int32)
 if mz is None or intensity is None:return raw,norm,count,np.nan,'missing_array'
 if len(mz)!=len(intensity):return raw,norm,count,np.nan,'length_mismatch'
 if not np.isfinite(mz).all() or not np.isfinite(intensity).all():return raw,norm,count,np.nan,'nonfinite'
 if (np.asarray(intensity)<0).any():return raw,norm,count,np.nan,'negative_intensity'
 try:tic=math.fsum(float(x) for x in intensity)
 except OverflowError:return raw,norm,count,np.nan,'nonfinite_TIC'
 if not math.isfinite(tic):return raw,norm,count,np.nan,'nonfinite_TIC'
 ordered=bool(np.all(mz[1:]>=mz[:-1]));values=np.asarray(intensity,dtype=np.float64)
 for i,m in enumerate(targets):
  half=m*ppm*1e-6
  if ordered:l=int(np.searchsorted(mz,m-half,'left'));r=int(np.searchsorted(mz,m+half,'right'));sel=values[l:r]
  else:sel=values[np.abs(np.asarray(mz,dtype=np.float64)-m)<=half]
  count[i]=len(sel);raw[i]=math.fsum(float(x) for x in sel)
 if tic>0:norm=raw/tic
 return raw,norm,count,tic,('empty' if len(mz)==0 else 'zero_TIC' if tic==0 else 'valid')
def hash_file(path):
 h=hashlib.sha256()
 with open(path,'rb') as f:
  for block in iter(lambda:f.read(8388608),b''):h.update(block)
 return h.hexdigest()
def run(config,mode,setname,output):
 cfg=json.loads(Path(config).read_text());d=cfg['datasets'][mode];t=list(csv.DictReader(open(d['targets'][setname]),delimiter='\t'));ids=[x['ID'] for x in t];mass=np.array([float(x['exact.mass']) for x in t]);valid_targets=len(ids)>0 and len(ids)==len(set(ids)) and len(mass)==len(set(mass)) and np.isfinite(mass).all() and (mass>0).all()
 if not valid_targets:raise ValueError('Targets require unique stable IDs and unique positive finite measured masses')
 if d.get('source_kind')!='original_stored_centroids':raise ValueError('Explicit original-centroid provenance is required; normalized outputs cannot be reused as raw input')
 for k in ['imzml','ibd']:
  if hash_file(d[k])!=d[k+'_sha256']:raise ValueError('Input checksum does not match registered original source: '+k)
 raw=[];norm=[];ct=[];tic=[];status=[];coords=[];sid=[];start=time.perf_counter();peak=0
 for id,xy,mz,v in spectra(d['imzml'],d['ibd']):
  a,n,c,den,st=measure(mz,v,mass,cfg['tolerance_ppm']);raw.append(a);norm.append(n);ct.append(c);tic.append(den);status.append(st);coords.append(xy);sid.append(id)
  if len(sid)%512==0:peak=max(peak,psutil.Process().memory_info().rss)
 if len(sid)!=d['expected_spectra'] or len(coords)!=len(set(coords)):raise ValueError('Coordinate count or uniqueness mismatch')
 np.savez_compressed(output,raw=raw,normalized=norm,window_count=ct,tic=tic,status=np.array(status),coordinates=np.array(coords),spectrum_id=np.array(sid),feature_id=np.array(ids),target_mz=mass)
 perf={'implementation_sha256':hash_file(__file__),'configuration_sha256':hash_file(config),'target_file_sha256':hash_file(d['targets'][setname]),'mode':mode,'target_set':setname,'seconds':time.perf_counter()-start,'peak_RSS_bytes_sampled':peak,'spectra':len(sid),'targets':len(ids),'status_counts':{k:status.count(k) for k in set(status)},'implementation':'standalone math.fsum + sorted centroid windows; no MSI.EAGLE normalization dependency'}
 Path(str(output)+'.json').write_text(json.dumps(perf,indent=2));print(json.dumps(perf),flush=True)
if __name__=='__main__':
 p=argparse.ArgumentParser();p.add_argument('--config',required=True);p.add_argument('--mode',choices=['POS','NEG'],required=True);p.add_argument('--set',dest='setname',required=True);p.add_argument('--output',required=True);a=p.parse_args();run(a.config,a.mode,a.setname,a.output)
