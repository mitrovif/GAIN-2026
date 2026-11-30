"""One printable page with every GAIN table. usage: build_all_tables.py <tables dir>"""
import sys,re,json,os,html
d=sys.argv[1]; I=json.load(open(d+'/index.json'))
heads=[];bodies=[];sec=None
for t in I['tables']:
    s=open(os.path.join(d,os.path.basename(t['file'])),encoding='utf-8').read()
    st=re.findall(r'<style[^>]*>.*?</style>',s,re.S); heads+= [x for x in st if x not in heads]
    b=re.search(r'<body[^>]*>(.*)</body>',s,re.S).group(1)
    if t['section']!=sec: sec=t['section']; bodies.append('<h2>%s</h2>'%html.escape(sec))
    bodies.append('<section class="t" id="t%s"><h3>Table %s: %s</h3>%s</section>'%(t['id'],t['id'],html.escape(t['title']),b))
page='''<!doctype html><html lang="en"><head><meta charset="utf-8"><title>GAIN Tables 2026</title>%s<style>body{font-family:Arial,sans-serif;margin:24px;color:#14234c}h1{font-size:22px}h2{font-size:18px;border-bottom:2px solid #4cc3c9;padding-bottom:4px;margin-top:32px}h3{font-size:14px;color:#3b71b3}.t{margin:18px 0 28px;page-break-inside:avoid}.meta{color:#5f6b87;font-size:12px}@media print{h2{page-break-before:always}h2:first-of-type{page-break-before:auto}}</style></head><body><h1>GAIN Tables 2026</h1><p class="meta">Computed %s · based on %s. Use your browser's Print to save as PDF.</p>%s</body></html>'''%(''.join(heads),html.escape(I['built_at'].replace('T',' ')),html.escape(I['basis']),''.join(bodies))
open(d+'/all.html','w',encoding='utf-8').write(page); I['all']='tables/all.html'; I.pop('docx',None)
I['docx_path']='OneDrive › EGRISS GAIN Survey 2026 › 10 Data › 01 Analysis Ready Files › GAIN_Tables_2026_%s.docx'%I['built_at'][:10]
json.dump(I,open(d+'/index.json','w'),ensure_ascii=False,indent=1); print(len(page))
