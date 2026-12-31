import re, pathlib, csv, sys, json
import yaml  # optional development-time dependency PyYAML
p=pathlib.Path(sys.argv[1] if len(sys.argv)>1 else '.').resolve()
ns=re.findall(r'^export\((.*?)\)',(p/'NAMESPACE').read_text(),re.M)
def scan(s,start,op='(',cl=')'):
    dep=0;q=None;esc=False;comment=False
    for i in range(start,len(s)):
        c=s[i]
        if comment:
            if c=='\n':comment=False
            continue
        if q:
            if esc:esc=False
            elif c=='\\':esc=True
            elif c==q:q=None
            continue
        if c in ('"',"'",'`'):q=c;continue
        if c=='#':comment=True;continue
        if c==op:dep+=1
        elif c==cl:
            dep-=1
            if dep==0:return s[start+1:i]
    raise ValueError(s[start:start+100])
def split(s):
    parts=[]; start=0; stack=[];q=None;esc=False
    for i,c in enumerate(s):
        if q:
            if esc:esc=False
            elif c=='\\':esc=True
            elif c==q:q=None
        elif c in '\"\'`':q=c
        elif c in '([{':stack.append(c)
        elif c in ')]}':stack.pop()
        elif c==',' and not stack:parts.append(s[start:i].strip());start=i+1
    return parts+[s[start:].strip()] if s.strip() else []
def norm(s):
    # tokenize outside quotes, preserve contents; normalize numeric decimal leading zero
    toks=re.findall(r'"(?:\\.|[^"\\])*"|\'(?:\\.|[^\'\\])*\'|`[^`]*`|\d+\.\d*|\.\d+|[A-Za-z_.][\w.]*|\d+|[^\s]',s)
    return ['0'+x if re.fullmatch(r'\.\d+',x) else x for x in toks]
rows=[]
for n in ns:
    found=[]
    for f in (p/'R').glob('*.R'):
        s=f.read_text(); m=re.search(r'^'+re.escape(n)+r'\s*<-\s*function\s*\(',s,re.M)
        if m:found.append((f,s,m))
    assert len(found)==1,(n,found)
    f,s,m=found[0]; a=scan(s,m.end()-1); prior=s[:m.start()].rstrip().splitlines(); block=[]
    for l in reversed(prior):
        if l.startswith("#'"):block.append(l)
        else:break
    b='\n'.join(reversed(block)); doc=(p/'man'/f'{n}.Rd').read_text(); um=re.search(r'\\usage\s*\{\s*'+re.escape(n)+r'\s*\(',doc); rd=scan(doc,um.end()-1) if um else ''
    ps=[x.split('=')[0].strip() for x in split(a)]
    rp=[i.strip() for x in re.findall(r"^#'\s*@param\s+([^\s]+)",b,re.M) for i in x.split(',')]
    dp=[i.strip() for x in re.findall(r'\\item\{([^}]+)\}',doc[doc.find('\\arguments{'):doc.find('\\value{') if '\\value{' in doc else len(doc)]) for i in x.split(',')]
    rows.append((n,str(f.relative_to(p)),a,rd,sorted(set(ps)-set(rp)),sorted(set(ps)-set(dp)),norm(a)==norm(rd)))
with (p/'audit/api_documentation_10C.csv').open('w',encoding='utf-8',newline='') as f:
    w=csv.writer(f);w.writerow(['function','source','source_formals','rd_formals','missing_roxygen_params','missing_rd_params','lexical_formals_match'])
    for n,src,a,rd,rp,dp,eq in rows:w.writerow([n,src,a,rd,';'.join(rp),';'.join(dp),eq])
site=yaml.safe_load((p/'_pkgdown.yml').read_text(encoding='utf-8'))
arts=[a for g in site['articles'] for a in g['contents']]
refs=[a for g in site['reference'] for a in g['contents']]
vigs=list((p/'vignettes').glob('*.Rmd'))
cat=(p/'vignettes/v20-api-example-catalog.Rmd').read_text(encoding='utf-8')
sections=re.split(r'^## `([A-Za-z_][A-Za-z0-9_.]*)\(\)`\s*$',cat,flags=re.M)
example_sections=dict(zip(sections[1::2],sections[2::2]))
checks={
  '80_public_topics':len(ns)==len(set(ns))==80 and len(rows)==80,
  'source_rd_formals_lexical_match':all(r[-1] for r in rows),
  'all_formals_documented_roxygen':all(not r[-3] for r in rows),
  'all_formals_documented_rd':all(not r[-2] for r in rows),
  'all_vignettes_indexed_once':len(arts)==len(set(arts))==len(vigs)==30 and set(arts)=={v.stem for v in vigs},
  'all_reference_topics_indexed_once':len(refs)==len(set(refs))==81 and set(refs)==set(ns)|{'mixedFlowR-package'},
  'vignette_titles_match_and_no_colons':all((m:=re.search(r'^title: "([^\n"]+)"',v.read_text(encoding='utf-8'),re.M)) and ':' not in m[1] and ('\\VignetteIndexEntry{'+m[1]+'}') in v.read_text(encoding='utf-8') for v in vigs),
  'all_catalog_sections_present':set(example_sections)==set(ns),
  'three_example_labels_per_catalog_section':all(len(re.findall(r'^# Example [123]\b',s,re.M))==3 for s in example_sections.values()),
  'batch_catalog_examples_have_calls':all(len(re.findall(r'\b'+n+r'\(',example_sections[n]))>=3 for n in ['mixed_batch','mixed_batch_table','mixed_batch_plot']),
}
result={'type':'textual_documentation_audit_not_R_parse','checks':checks,'topics':len(rows),'vignettes':len(vigs),'catalog_labeled_examples':sum(len(re.findall(r'^# Example [123]\b',s,re.M)) for s in example_sections.values()),'R_runtime_validation':'not_run','documentation_rendering':'not_run'}
(p/'audit/documentation_static_10C.json').write_text(json.dumps(result,ensure_ascii=False,indent=2)+'\n',encoding='utf-8')
print(json.dumps(result,ensure_ascii=False,indent=2))
if not all(checks.values()): sys.exit(2)
