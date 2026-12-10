from pathlib import Path
import pandas as pd,numpy as np,json
import argparse
a=argparse.ArgumentParser();a.add_argument('--project',required=True);a.add_argument('--report',required=True);args=a.parse_args();p=Path(args.project);reports=[]
for f in sorted((p/'MALDIPixelQuant_ProjectFiles/results').rglob('*.xlsx')):
 names=pd.ExcelFile(f).sheet_names
 if not any(n.startswith('All_Features_') for n in names):continue
 name=next(s for s in names if s.startswith('All_Features_'));d=pd.read_excel(f,sheet_name=name);method=name.replace('All_Features_','').replace('TIC_Normalized','TIC');maxdiff=0
 for row in d.itertuples(index=False):
  k=int(row.target_id.split('_')[-1])-1
  for cond in ['Control','Exposed']:
   for rep in [1,2,3]:
    arr=[]
    for y in range(1,5):
     for x in range(1,5):
      v=(np.arange(6)+1)*100.*(1+.1*rep)*(1+.02*x+.01*y)
      if cond=='Exposed':v*=np.array([2,.5,1.5,1,3,.75])
      if (x+y)%5==0:v[1]=0
      spectrum=np.r_[10000.,np.column_stack([v,v*.15]).ravel()];positive=spectrum[spectrum>0]
      den={'RAW':1.,'TIC':spectrum.sum(),'RMS':np.sqrt(np.mean(positive**2)),'MEDIAN':np.median(positive)}[method];arr.append(v[k]/den*(1 if method=='RAW' else 1e6))
    column=next(c for c in d.columns if c.startswith(f'{cond}_R{rep}_'))
    actual=getattr(row,column);delta=abs(actual-np.mean(arr));maxdiff=max(maxdiff,delta);np.testing.assert_allclose(actual,np.mean(arr),rtol=1e-12,atol=1e-12)
 if 'Jackknife_Log2FC' in names:
  jk=pd.read_excel(f,sheet_name='Jackknife_Log2FC')
  for z in jk.itertuples(index=False):
   row=d[(d.ion_mode==z.ion_mode)&(d.target_id==z.target_id)].iloc[0]
   a=np.array([row[next(c for c in d.columns if c.startswith(f'Control_R{i}_'))] for i in [1,2,3]]);b=np.array([row[next(c for c in d.columns if c.startswith(f'Exposed_R{i}_'))] for i in [1,2,3]])
   vals=[np.log2(np.delete(b,i).mean()/np.delete(a,i).mean()) for i in range(3)]
   np.testing.assert_allclose(vals,[z.JK_Omit_R1_Log2FC,z.JK_Omit_R2_Log2FC,z.JK_Omit_R3_Log2FC],rtol=0,atol=1e-12)
 reports.append(dict(method=method,features=len(d),maximum_original_spectrum_sample_mean_error=maxdiff,jackknife_verified='Jackknife_Log2FC' in names))
assert len(reports)==4 and {v['method'] for v in reports}=={'TIC','RAW','RMS','MEDIAN'}, 'Expected four complete method-specific workbooks'
assert all(v['jackknife_verified'] and v['features']==12 for v in reports), 'Missing jackknife results or feature rows'
print(reports);Path(args.report).write_text(json.dumps(reports,indent=2))
