"""Give every desk sub-page (tables/*.html) a Close / Back bar, hidden when printing.
Inside the desk's viewer it asks the desk to close the viewer; opened on its own it goes back, or closes the tab.
usage: python3 add_back.py <tables dir>   (idempotent)"""
import glob, os, sys
BAR = ('<div id="gain-back" style="position:sticky;top:0;z-index:999;display:flex;gap:10px;align-items:center;padding:6px 12px;background:#0072bc;color:#fff;font:600 14px/1.3 system-ui,sans-serif">'
       '<button type="button" onclick="(function(){if(window.parent!==window){window.parent.postMessage(\'gain-close-viewer\',\'*\');return;}if(history.length>1){history.back();}else{window.close();setTimeout(function(){alert(\'Close this tab to go back to the GAIN Survey Portal.\');},300);}})()" '
       'style="font:inherit;background:#fff;color:#0072bc;border:0;border-radius:6px;padding:5px 12px;cursor:pointer">✕ Close</button>'
       '<span>GAIN 2026 tables</span><span style="flex:1"></span>'
       '<button type="button" onclick="window.print()" style="font:inherit;background:transparent;color:#fff;border:1px solid #fff;border-radius:6px;padding:4px 10px;cursor:pointer">Print / save as PDF</button></div>'
       '<style>@media print{#gain-back{display:none!important}}</style>'
       '<script>try{if(window.frameElement&&window.frameElement.id==="gtframe")document.getElementById("gain-back").style.display="none";}catch(e){}</script>')
n = 0
for f in glob.glob(os.path.join(sys.argv[1], '*.html')):
    s = open(f, encoding='utf-8').read()
    if 'id="gain-back"' in s:
        a = s.find('<div id="gain-back"'); b = s.find('</style>', a) + 8
        if s.startswith('<script>', b): b = s.find('</script>', b) + 9
        s = s[:a] + s[b:]
    i = s.find('<body'); j = s.find('>', i) + 1 if i >= 0 else 0
    s = s[:j] + BAR + s[j:]; open(f, 'w', encoding='utf-8').write(s); n += 1
print('close bar added to %d page(s)' % n)
