from pathlib import Path
import re,csv,json,sys
p=Path(sys.argv[1] if len(sys.argv)>1 else '.').resolve()
desc=(p/'DESCRIPTION').read_text(encoding='utf-8')
def field(name):
    m=re.search(r'^'+name+r':\s*(.*?)(?=^\w|\Z)',desc,re.M|re.S)
    return {re.sub(r'\s*\(.*?\)','',x.strip()) for x in m[1].split(',')} if m else set()
imports,suggests=field('Imports'),field('Suggests')
code=(p/'R/dependency-guards.R').read_text(encoding='utf-8')
registry=set(re.findall(r'"([\w.]+)"',code.split('.mf_dependency_minimum')[0]))
rows={}
for f in sorted((p/'R').glob('*.R')):
    for i,line in enumerate(f.read_text(encoding='utf-8').splitlines(),1):
        if line.lstrip().startswith('#'): continue
        for pkg,fun in re.findall(r'\b([\w.]+):::{0,1}([\w.]+)',line):
            rows.setdefault((pkg,fun),set()).add(f'{f.name}:{i}')
with (p/'audit/dependency_namespace_calls_10D.csv').open('w',encoding='utf-8',newline='') as f:
    w=csv.writer(f);w.writerow(['package','symbol','declared_as','source_locations','runtime_export_verified']);
    for (pkg,fun),loc in sorted(rows.items()): w.writerow([pkg,fun,'Imports' if pkg in imports else 'Suggests' if pkg in suggests else 'base' if pkg=='base' else 'undeclared',';'.join(sorted(loc)),'not_run'])
undeclared=sorted({pkg for pkg,fun in rows if pkg not in imports|suggests|{'base'}})
checks={'suggests_registry_exact':registry==suggests,'direct_namespace_calls_declared':not undeclared,'pkgdown_declared':'pkgdown' in suggests,'grDevices_declared':'grDevices' in imports,'no_silent_skip_in_formula_helper':'if (!requireNamespace(p, quietly = TRUE)) next' not in (p/'R/utils.R').read_text(),'no_silent_skip_in_manual_attach':all('if(requireNamespace(p,quietly=TRUE) &&' not in (p/'R'/f).read_text() for f in ['agronomy.R','gamlss.R']),'local_preflight_exists':(p/'tools/validate_dependencies.R').is_file()}
r={'checks':checks,'suggests_count':len(suggests),'namespace_symbols':len(rows),'undeclared':undeclared,'runtime':'not_run'}
(p/'audit/dependency_static_10D.json').write_text(json.dumps(r,indent=2)+'\n');print(json.dumps(r,indent=2));sys.exit(0 if all(checks.values()) else 2)
