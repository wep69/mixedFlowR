"""10E local evidence runner. No installation of dependencies or release promotion.
Exit 1: failed/blocked; 2: executed, review required. Never returns release approval.
"""
import argparse, csv, datetime, hashlib, json, os, pathlib, re, shutil, subprocess, sys, uuid

P = pathlib.Path
MANIFEST = 'inst/metadata/source_manifest.csv'

def now(): return datetime.datetime.now(datetime.timezone.utc).isoformat()
def sha(p):
    h=hashlib.sha256()
    with p.open('rb') as f:
        for chunk in iter(lambda:f.read(1024*1024),b''): h.update(chunk)
    return h.hexdigest()
def write_json(p, x):
    tmp = p.with_suffix(p.suffix + '.tmp')
    tmp.write_text(json.dumps(x, indent=2, ensure_ascii=False)+'\n', encoding='utf-8')
    tmp.replace(p)
def read_csv(p):
    with p.open(encoding='utf-8-sig', newline='') as f: return list(csv.DictReader(f))
def write_csv(p, rows, fields):
    with p.open('w', encoding='utf-8', newline='') as f:
        w=csv.DictWriter(f, fieldnames=fields); w.writeheader(); w.writerows(rows)
def manifest_errors(root):
    rows=read_csv(root/MANIFEST); seen=set(); bad=[]
    for r in rows:
        name=r['path']; rel=P(name); p=root/rel
        if rel.is_absolute() or '..' in rel.parts or name in seen or name==MANIFEST or p.is_symlink() or not p.resolve().is_relative_to(root):
            bad.append('invalid manifest path: '+name); continue
        seen.add(name)
        if not p.is_file() or p.stat().st_size!=int(r['bytes']) or sha(p)!=r['sha256']: bad.append('mismatch: '+name)
    actual={p.relative_to(root).as_posix() for p in root.rglob('*') if p.is_file() or p.is_symlink()}-{MANIFEST}
    bad.extend('untracked: '+x for x in sorted(actual-seen))
    return bad

def check_status(log):
    if not log.is_file(): return 'missing'
    matches=re.findall(r'^Status:\s*(.+)$',log.read_text(encoding='utf-8',errors='replace'),re.M)
    if len(matches)!=1: return 'unverified'
    status=matches[0].strip()
    if status=='OK': return 'clean'
    if re.fullmatch(r'\d+ NOTE[S]?',status): return 'notes_review'
    return 'failure'

def gate_rows(spec, steps, pilot):
    result=[]
    for r in spec:
        names=r['steps'].split(';'); statuses=[steps.get(n,'not_run') for n in names]
        if any(s in ('failed','blocked') for s in statuses): status='failed_or_blocked'
        elif any(s!='completed' for s in statuses): status='pending_execution'
        elif pilot and r['gate'] in ('G12','G21','G22'): status='pilot_only'
        else: status='review_required'
        result.append(dict(gate=r['gate'],title=r['title'],status=status,steps=r['steps'],review=r['review']))
    return result

def main():
    ap=argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--source',default=str(P(__file__).resolve().parents[1]))
    ap.add_argument('--out',required=True); ap.add_argument('--profile',choices=['pilot','confirmatory'],default='pilot')
    ap.add_argument('--replicates',type=int); ap.add_argument('--bootstrap-replicates',type=int)
    ap.add_argument('--r-bin',help='Directory containing R.exe and Rscript.exe')
    ap.add_argument('--stan-backend',choices=['rstan','cmdstanr'],default='rstan')
    a=ap.parse_args(); root=P(a.source).resolve(); out=P(a.out).resolve()
    reps=a.replicates if a.replicates is not None else (20 if a.profile=='pilot' else 5000)
    inner=a.bootstrap_replicates if a.bootstrap_replicates is not None else (40 if a.profile=='pilot' else 999)
    if reps<1 or inner<20 or (a.profile=='confirmatory' and (reps<5000 or inner<999)): ap.error('Invalid replication counts for profile')
    if root==out or root in out.parents or out.exists(): ap.error('Use a new directory outside source')
    out.mkdir(parents=True); logs=out/'logs'; logs.mkdir(); spec=read_csv(root/'audit/gates_10E.csv')
    state=dict(execution_id=uuid.uuid4().hex,started_at=now(),profile=a.profile,replicates=reps,bootstrap_replicates=inner,source=str(root),source_version=json.loads((root/'inst/metadata/build_state.json').read_text())['version'],source_manifest_sha256=sha(root/MANIFEST),source_commit_baseline=json.loads((root/'inst/metadata/build_state.json').read_text()).get('source_commit_baseline'),release_approved=False,status='running',steps=[])
    statuses={}; env=os.environ.copy(); work=out/'source'; lib=out/'library'; lib.mkdir(); # Preserve original library discovery until R has reported its actual paths.
    env['_R_CHECK_FORCE_SUGGESTS_']='true'; env['NOT_CRAN']='true'; env['VDIFFR_RUN_TESTS']='true'; env.pop('VDIFFR_SKIP',None)
    env.pop('R_TESTS',None)
    def save():
        write_json(out/'execution.json',state)
        write_csv(out/'gates.csv',gate_rows(spec,statuses,a.profile=='pilot'),['gate','title','status','steps','review'])
    def record(name,status,**extra):
        statuses[name]=status; state['steps'].append(dict(name=name,status=status,**extra)); save(); return status=='completed'
    def run(name,cmd,cwd=work):
        log=logs/(name+'.log'); start=now(); cmd=list(map(str,cmd)); print(name,flush=True)
        try:
            with log.open('w',encoding='utf-8') as f:
                f.write(repr(cmd)+'\n'); f.flush(); result=subprocess.run(cmd,cwd=cwd,env=env,stdout=f,stderr=subprocess.STDOUT,check=False)
            return record(name,'completed' if result.returncode==0 else 'failed',command=cmd,started_at=start,ended_at=now(),exit_code=result.returncode,log=log.relative_to(out).as_posix())
        except (OSError,KeyboardInterrupt) as e:
            record(name,'failed',command=cmd,started_at=start,ended_at=now(),detail=str(e),log=log.relative_to(out).as_posix())
            if isinstance(e,KeyboardInterrupt): raise
            return False
    def finish():
        state['ended_at']=now(); expected={n for g in spec for n in g['steps'].split(';')}; state['missing_steps']=sorted(expected-set(statuses)); state['status']='failed_or_blocked' if state['missing_steps'] or any(s in ('failed','blocked') for s in statuses.values()) else 'review_required'
        # Hash all evidence and the built archive, but not the manifest itself or mutable source copy.
        paths=[p for p in out.rglob('*') if p.is_file() and not any(q in p.relative_to(out).parts for q in ('source','library')) and p.name not in ('evidence_index.csv','execution.json','gates.csv')]
        write_csv(out/'evidence_index.csv',[dict(path=p.relative_to(out).as_posix(),bytes=p.stat().st_size,sha256=sha(p)) for p in sorted(paths)],['path','bytes','sha256'])
        save(); return 1 if state['status']=='failed_or_blocked' else 2
    save()
    try:
        bad=manifest_errors(root)
        if not record('manifest','failed' if bad else 'completed',errors=bad): return finish()
        r=shutil.which('R',path=a.r_bin) if a.r_bin else shutil.which('R'); rs=shutil.which('Rscript',path=a.r_bin) if a.r_bin else shutil.which('Rscript')
        if not record('toolchain','completed' if r and rs else 'blocked',R=r,Rscript=rs): return finish()
        if a.r_bin: env['PATH']=str(P(a.r_bin).resolve())+os.pathsep+env.get('PATH','')
        shutil.copytree(root,work)
        # Query the original R library paths before adding the isolated install library.
        libquery=out/'original-library-paths.txt'
        if not run('library_paths',[rs,'--vanilla','-e','writeLines(.libPaths(), commandArgs(TRUE)[1])',libquery]): return finish()
        if not libquery.is_file():
            record('library_paths_evidence','failed',detail='Missing .libPaths() evidence'); return finish()
        env['R_LIBS_USER']=os.pathsep.join([str(lib)]+[x for x in libquery.read_text(encoding='utf-8-sig',errors='replace').splitlines() if x.strip()])
        def Rstep(name,script,*args): return run(name,[rs,'--vanilla',script,*args])
        Rstep('session','tools/release_evidence.R','session',out)
        if not Rstep('parse','tools/release_evidence.R','parse',out): return finish()
        for order in ('sandwich-first','club-first'): Rstep('dependency_'+order,'tools/validate_dependencies.R',work,out/'dependencies',order)
        Rstep('dependency_required','tools/release_evidence.R','dependencies',out)
        if not Rstep('roxygen','tools/regenerate_docs.R',work): return finish()
        if not Rstep('parse_regenerated','tools/release_evidence.R','parse',out): return finish()
        Rstep('tests','tools/release_evidence.R','tests',out)
        Rstep('registry','tools/release_evidence.R','registry',out)
        # Full build/check without disabling vignettes, examples or manual.
        # Preserve candidate visual snapshots and generated documentation separately.
        for rel in ('man','tests/testthat/_snaps'):
            if (work/rel).is_dir(): shutil.copytree(work/rel,out/'generated'/rel)
        shutil.copy2(work/'NAMESPACE',out/'generated'/'NAMESPACE')
        if not run('build',[r,'CMD','build',work],cwd=out): return finish()
        archives=list(out.glob('mixedFlowR_*.tar.gz'))
        if not record('archive','completed' if len(archives)==1 else 'failed',archives=[str(x) for x in archives]): return finish()
        tar=archives[0]; state['archive_sha256']=sha(tar); save()
        run('check',[r,'CMD','check','--as-cran',tar],cwd=out)
        check=check_status(out/'mixedFlowR.Rcheck/00check.log')
        record('check_summary','completed' if check in ('clean','notes_review') else 'failed',check_status=check)
        if not run('install',[r,'CMD','INSTALL','--library='+str(lib),tar],cwd=out): return finish()
        Rstep('installed_api','tools/release_evidence.R','installed_api',out)
        Rstep('documentation','tools/release_evidence.R','site',out)
        Rstep('bootstrap_psock','tools/validate_bootstrap_psock.R')
        Rstep('batch_psock','tools/validate_batch_psock.R')
        Rstep('simulation_metrics','tools/validate_simulation_metrics.R')
        Rstep('bayes','tools/release_evidence.R','bayes',out,a.stan_backend)
        sim=out/'simulations'; sim.mkdir()
        for i in range(1,29): Rstep(f'SIM{i:02d}','tools/release_evidence.R','simulation',out,f'SIM{i:02d}',str(reps),str(inner))
        if run('simulation_triage',[sys.executable,'tools/review_simulation_gates.py',sim,out/'simulation_gate_triage.csv',str(reps),str(inner)]):
            tri=read_csv(out/'simulation_gate_triage.csv'); bad=[x for x in tri if x['status'] in ('fail','missing')]
            record('simulation_thresholds','failed' if bad or not tri else 'completed',adverse_rows=len(bad),scope='partial; never scientific approval')
        return finish()
    except (Exception,KeyboardInterrupt) as e:
        record('runner_exception','failed',detail=repr(e)); return finish()

if __name__=='__main__': sys.exit(main())
