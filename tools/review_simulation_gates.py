"""Triage only: missing evidence, adverse bounds and partial scope prevent approval."""
import csv, pathlib, sys, math
root, output = map(pathlib.Path,sys.argv[1:3]); reps, inner = map(int,sys.argv[3:5])
rows=[]
def row(sid,config,method,metric,value,criterion,status):
    rows.append(dict(scenario=sid,configuration=config,method=method,metric=metric,value=value,criterion=criterion,status=status))
def num(x):
    try:
        y=float(x); return y if math.isfinite(y) else None
    except (ValueError,TypeError): return None
for i in range(1,29):
    sid=f'SIM{i:02d}'; p=root/f'{sid}_summary.csv'
    if not p.exists(): row(sid,'','','execution','','summary required','missing'); continue
    with p.open(encoding='utf-8-sig',newline='') as f: data=list(csv.DictReader(f))
    if not data: row(sid,'','','execution','','nonempty summary required','missing'); continue
    for r in data:
        c,m=r.get('configuration',''),r.get('method','')
        if i in (25,27,28): row(sid,c,m,'negative_design',r.get('status',''),'guard_pass','candidate_pass' if r.get('status')=='guard_pass' else 'fail'); continue
        count=num(r.get('planned')); sufficient=count is not None and count>=5000 and reps>=5000 and (i not in (5,24) or inner>=999)
        row(sid,c,m,'replicates',count,'>=5000 per configuration and inner >=999 if needed','candidate_pass' if sufficient else 'pilot_only')
        # Naive/misspecified comparators are descriptive, not expected to pass nominal gates.
        comparator=m in ('naive_lm','iid_residual') or i==23
        for col,threshold,lower in [('fit_success_lower',.95,True),('coverage_lower_verified' if 'coverage_lower_verified' in r else 'coverage_lower',.925,True),('typeI_upper' if 'typeI_upper' in r else 'rejection_upper_worst',.075,False),('FDR_upper',.075,False),('FWER_upper',.075,False)]:
            if col=='rejection_upper_worst' and c!='null': continue
            value=num(r.get(col));
            if value is None: continue
            status='descriptive_comparator' if comparator else 'pilot_only' if not sufficient else 'candidate_pass' if (value>=threshold if lower else value<=threshold) else 'fail'
            row(sid,c,m,col,value,('>=' if lower else '<=')+str(threshold),status)
        row(sid,c,m,'scope','','complete targets and parameter-specific recovery thresholds','manual_review_required')
with output.open('w',encoding='utf-8',newline='') as f:
    w=csv.DictWriter(f,fieldnames=['scenario','configuration','method','metric','value','criterion','status']);w.writeheader();w.writerows(rows)
print('Triage only; no release approval. Rows:',len(rows))
