"""Run local validation in an isolated source copy. Does not approve a release."""
import argparse, csv, datetime, hashlib, json, os, pathlib, shutil, subprocess, sys, uuid
ap=argparse.ArgumentParser()
ap.add_argument('--source',default=str(pathlib.Path(__file__).resolve().parents[1]))
ap.add_argument('--out',required=True,help='New output directory outside source tree')
ap.add_argument('--replicates',type=int,default=5000)
ap.add_argument('--bootstrap-replicates',type=int,default=999,help='Inner bootstrap count for SIM05/SIM24')
args=ap.parse_args()
source=pathlib.Path(args.source).resolve(); out=pathlib.Path(args.out).resolve()
if out==source or source in out.parents: raise SystemExit('Use an output directory outside the source tree.')
if args.replicates<1 or args.bootstrap_replicates<20: raise SystemExit('replicates must be positive and bootstrap-replicates >= 20')
out.mkdir(parents=True,exist_ok=False)
run_id=uuid.uuid4().hex
manifest=source/'inst/metadata/source_manifest.csv'
state={'execution_id':run_id,'executed_at':datetime.datetime.now(datetime.timezone.utc).isoformat(),'snapshot_manifest_sha256':hashlib.sha256(manifest.read_bytes()).hexdigest(),'source_commit_baseline':json.loads((source/'inst/metadata/build_state.json').read_text()).get('source_commit_baseline'),'source_version':json.loads((source/'inst/metadata/build_state.json').read_text()).get('version'),'replicates':args.replicates,'bootstrap_replicates':args.bootstrap_replicates,'release_approved':False,'steps':[]}
def save(): (out/'execution.json').write_text(json.dumps(state,indent=2),encoding='utf-8')
def verify():
    bad=[]
    with manifest.open(encoding='utf-8',newline='') as f:
        for row in csv.DictReader(f):
            q=source/row['path']
            if not q.is_file() or hashlib.sha256(q.read_bytes()).hexdigest()!=row['sha256']: bad.append(row['path'])
    return bad
state['manifest_mismatches']=verify();save()
if state['manifest_mismatches']: raise SystemExit('Source hashes differ: see execution.json')
if not shutil.which('R') or not shutil.which('Rscript'):
    state['status']='blocked_missing_R';save();raise SystemExit('R and Rscript required in PATH')
work=out/'source';shutil.copytree(source,work); lib=out/'library';lib.mkdir();env=os.environ.copy();env['R_LIBS_USER']=str(lib)+os.pathsep+env.get('R_LIBS_USER','') if env.get('R_LIBS_USER') else str(lib)
def run(name,cmd,cwd=work):
    log=out/(name+'.log');start=datetime.datetime.now(datetime.timezone.utc).isoformat()
    with log.open('w',encoding='utf-8') as f:
        f.write(repr(cmd)+'\n');f.flush()
        result=subprocess.run(cmd,cwd=cwd,env=env,stdout=f,stderr=subprocess.STDOUT)
    state['steps'].append({'name':name,'command':cmd,'started_at':start,'exit_code':result.returncode,'status':'completed' if result.returncode==0 else 'error','log':log.name});save();return result.returncode==0
run('session',['Rscript','--vanilla','-e','print(sessionInfo()); print(installed.packages()[,c("Package","Version","LibPath")])'])
parsed=run('parse',['Rscript','--vanilla','-e','for(f in list.files("R",full.names=TRUE,pattern="[.]R$")) parse(f)'])
if not parsed: state['status']='parse_error';save();sys.exit(1)
# Original runner regenerates docs in isolated source, runs tests and rcmdcheck.
run('validate_local',['Rscript','--vanilla','tools/validate_local.R','.'])
run('tests',['Rscript','--vanilla','-e','testthat::test_local(reporter="summary",stop_on_failure=TRUE)'])
built=run('build',['R','CMD','build','--no-build-vignettes',str(work)],cwd=out)
tars=list(out.glob('mixedFlowR_*.tar.gz'))
if built and len(tars)==1:
    run('check',['R','CMD','check','--as-cran','--no-manual',str(tars[0])],cwd=out)
    if run('install',['R','CMD','INSTALL','--library='+str(lib),str(tars[0])],cwd=out):
        run('bootstrap_psock',['Rscript','--vanilla','tools/validate_bootstrap_psock.R'])
        run('batch_psock',['Rscript','--vanilla','tools/validate_batch_psock.R'])
        run('simulation_metrics',['Rscript','--vanilla','tools/validate_simulation_metrics.R'])
        for num in range(1,29):
            sid=f'SIM{num:02d}'
            code=f"""dir.create('validation-results',showWarnings=FALSE); source('data-raw/simulations/run_consolidated_simulations.R'); x <- run_consolidated_scenario('{sid}',n_rep={args.replicates}L,B={args.bootstrap_replicates}L); write.csv(x,file.path('validation-results','{sid}_replicates.csv'),row.names=FALSE); y <- summarise_consolidated_scenario(x); write.csv(y,file.path('validation-results','{sid}_summary.csv'),row.names=FALSE); print(y); if('configuration' %in% names(x)) {{ if(!any(x$status %in% c('extracted','covariance_only'))) stop('No estimand extracted; inspect replicate ledger.') }} else if(!all(x$status=='guard_pass')) stop('Design guard failed.')"""
            run(sid,['Rscript','--vanilla','-e',code])
        state['scenario_routes_declared']=[f'SIM{i:02d}' for i in range(1,29)]
        state['scenario_scope']='candidate partial; check audit/simulation_scope_10A.csv; no scientific approval inferred from completion'
        state['scenario_artifacts']=[{'path':str(f.relative_to(out)),'sha256':hashlib.sha256(f.read_bytes()).hexdigest()} for f in sorted((work/'validation-results').glob('*.csv'))]
        state['simulation_gate_review']='required; execution exit code is not statistical approval'; save()
        run('simulation_gate_triage',[sys.executable,'tools/review_simulation_gates.py',str(work/'validation-results'),str(out/'simulation_gate_triage.csv'),str(args.replicates),str(args.bootstrap_replicates)]) 
state['status']='completed_with_review_required';save()
# Exit code zero is intentionally not a release verdict. A log and manual gate review remain required.
