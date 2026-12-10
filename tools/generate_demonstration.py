"""Generate synthetic MSI demonstration inputs outside the source tree."""
from pathlib import Path
import argparse, csv, hashlib, json, os, uuid
from unittest.mock import patch
import numpy as np
from pyimzml.ImzMLWriter import ImzMLWriter

ROOT=Path(__file__).resolve().parents[1]
MASSES=np.array([300.1234,450.2345,600.3456,750.4567,800.5678,900.6789])
FACTORS=np.array([2.,.5,1.5,1.,3.,.75])

def table(path,rows):
    with path.open('w',newline='',encoding='utf-8') as f:
        w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)

def generate(destination):
    out=Path(destination).resolve()
    if out==ROOT or ROOT in out.parents:raise ValueError('Choose an output directory outside the source tree')
    out.mkdir(parents=True,exist_ok=False)
    expected=[];samples=[]
    for mode in ['POS','NEG']:
        d=out/mode;d.mkdir();catalog=[];mzmine=[]
        for k,mass in enumerate(MASSES):
            name=f'Synthetic candidate {chr(65+k)}' if k<5 else ''
            catalog.append(dict(feature_id=f'{mode}|MZ_{k+1:06}',original_feature_id=str(k+1),target_mz=mass,ion_mode=mode,is_annotated=k<5,annotation_name=name,annotation_adduct='[M+H]+' if mode=='POS' else '[M-H]-'))
            mzmine.append({'id':k+1,'mz':mass,'Compound name':name,'Molecular formula':'','Adduct':catalog[-1]['annotation_adduct']})

        from generic_script04_adapter import REQUIRED_ANNOTATION_COLUMNS
        for row in mzmine:
            for key in REQUIRED_ANNOTATION_COLUMNS: row.setdefault(key,'')
            row['preferred_annotation:compound_name']=row['Compound name']
            row['preferred_annotation:adduct']=row['Adduct']
        table(d/'MZmine_Aligned.csv',mzmine);table(d/'Registered_Catalog.csv',catalog)
        table(d/'Independent_Reference.csv',[dict(feature_id=r['feature_id'],target_mz=r['target_mz'],log2FC=float(np.log2(FACTORS[k])),normalization='TIC',numerator='Exposed',reference='Control') for k,r in enumerate(catalog)])
        for replicate in range(1,4):
            for condition in ['Control','Exposed']:
                stem=f'{mode}_{condition}_R{replicate}';records=[]
                for y in range(1,5):
                    for x in range(1,5):
                        v=(np.arange(6)+1)*100.*(1+.1*replicate)*(1+.02*x+.01*y)
                        if condition=='Exposed':v=v*FACTORS
                        if (x+y)%5==0:v[1]=0
                        records.append((x,y,v))
                write(d,stem,records,mode)
                samples.append(dict(ion_mode=mode,condition=condition,replicate=f'R{replicate}',sample_id=stem,imzml=f'{mode}/{stem}.imzML',ibd=f'{mode}/{stem}.ibd',pixels=16))
        records=[];ssc=[];regions=[]
        for y in range(1,41):
            for x in range(1,25):
                upper=((x-12.5)/9)**2+((y-10)/7)**2<=1
                lower=((x-12.5)/9)**2+((y-31)/7)**2<=1
                region='Control' if upper else 'Exposed' if lower else ''
                cluster=2 if upper else 3 if lower else 1
                v=(np.arange(6)+1)*100.*(1+.005*x+.003*y)
                if region=='Exposed':v*=FACTORS
                if not region:v*=.03
                if (x+y)%7==0:v[1]=0
                records.append((x,y,v));ssc.append(dict(x=x,y=y,z=1,cluster=cluster))
                regions.append(region)
        write(d,f'{mode}_Spatial',records,mode);table(d/'SSC_Coordinates.csv',ssc)
        for norm in ['RAW','TIC']:
            vals=np.array([r[2] for r in records]);tic=np.array([10000.+sum(r[2])*1.15 for r in records]);a=vals*1.15 if norm=='RAW' else vals*1.15/tic[:,None]
            for k,row in enumerate(catalog):
                means={r:float(a[np.array(regions)==r,k].mean()) for r in ['Control','Exposed']}
                expected.append(dict(ion_mode=mode,feature_id=row['feature_id'],normalization=norm,Control_mean=means['Control'],Exposed_mean=means['Exposed'],log2FC=float(np.log2(means['Exposed']/means['Control'])),Control_pixels=regions.count('Control'),Exposed_pixels=regions.count('Exposed')))
    table(out/'Sample_Manifest.csv',samples);table(out/'Expected_Regional_Results.csv',expected)
    files={str(f.relative_to(out)).replace('\\','/'):hashlib.sha256(f.read_bytes()).hexdigest() for f in out.rglob('*') if f.is_file()}
    (out/'Input_SHA256.json').write_text(json.dumps(files,indent=2),encoding='utf-8')
    print('Synthetic inputs generated:',out)

def write(d,stem,records,mode):
    # Fixed UUIDs and relative run IDs make the generated acquisitions portable.
    uid=uuid.uuid5(uuid.NAMESPACE_URL,'MALDIPixelQuant.synthetic.v1/'+stem)
    previous=os.getcwd();os.chdir(d)
    try:
        with patch('uuid.uuid4',return_value=uid):
            with ImzMLWriter(stem+'.imzML',mz_dtype=np.float64,intensity_dtype=np.float64,mode='processed',spec_type='centroid',polarity='positive' if mode=='POS' else 'negative') as w:
                for x,y,v in records:
                    mz=np.r_[100.,np.column_stack([MASSES,MASSES+.0005]).ravel()]
                    intensity=np.r_[10000.,np.column_stack([v,v*.15]).ravel()]
                    w.addSpectrum(mz,intensity,(x,y,1))
    finally:os.chdir(previous)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--output',required=True);generate(p.parse_args().output)
