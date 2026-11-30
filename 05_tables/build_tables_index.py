"""Index of the GAIN tables HTML files for the desk's GAIN tables tab. usage: build_tables_index.py <tables dir> <clean.log> <basis text>"""
import sys,re,glob,os,html,json,datetime
d,logf,basis=sys.argv[1:4]
SEC={'1':'Section 1. Overall trends','2':'Section 2. Analysis of examples','3':'Section 3. Methodological developments','4':'Section 4. EGRISS publications','5':'Section 5. GRF pledges','6':'Section 6. Future examples'}
EXTRA={'1.7.a':'Countries using the Recommendations (country-led), by year and cumulative, 2021-2026','1.7.b':'Countries using the Recommendations through census, national surveys or administrative data, 2021-2026','1.7.c':'Country profile: Arab States, GAIN 2021-2026'}
def key(f):
    n=os.path.basename(f)[3:-5]; return [int(x) if x.isdigit() else x for x in n.split('.')]
tabs=[]
for f in sorted(glob.glob(d+'/ar.*.html'),key=key):
    n=os.path.basename(f)[3:-5]; t=open(f,encoding='utf-8').read()
    cap=re.findall(r'<caption[^>]*>(.*?)</caption>',t,re.S)
    title=html.unescape(re.sub('<[^>]+>','',cap[0])).strip() if cap else EXTRA.get(n,'')
    title=re.sub(r'^Table [\d.a-z]+:\s*','',title)
    tabs.append(dict(id=n,title=title,section=SEC.get(n.split('.')[0],''),file='tables/ar.%s.html'%n,new=n.startswith('1.7')))
log=open(logf).read()
m=re.search(r'2026 examples: (\d+) in export, (\d+) excluded \(dup (\d+), repeat (\d+), below threshold (\d+)\), (\d+) kept',log)
meta=dict(built_at=datetime.datetime.now().isoformat(timespec='minutes'), basis=basis, tables=tabs, docx='tables/GAIN_Tables_2026.docx',
  examples=dict(zip(['export','excluded','dup','repeat','threshold','kept'],[int(x) for x in m.groups()])) if m else {})
# merged duplicates leave too (one record kept, filled from the other); count only merges that dropped a 2026 example
merged=len(re.findall(r'Example merge: kept GAIN \d+ #\d+, filled from GAIN 2026 #', log))
if meta['examples'] and merged: meta['examples']['merged']=merged; meta['examples']['kept']-=merged
json.dump(meta,open(d+'/index.json','w'),ensure_ascii=False,indent=1)
print(len(tabs), meta['examples'])
