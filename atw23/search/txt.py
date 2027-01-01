import re,html,sys
s=open(sys.argv[1],errors='replace').read(); s=re.sub(r'(?is)<(script|style).*?</\1>','',s); s=re.sub(r'(?i)<(br|/p|/tr|/div|/li|/h\d)[^>]*>','\n',s); s=re.sub(r'(?i)</t[dh]>','\t',s); s=html.unescape(re.sub(r'<[^>]+>','',s)); print(re.sub(r'\n\s*\n\s*\n+','\n\n',s))
