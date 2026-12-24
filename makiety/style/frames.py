"""Porównanie kadrów narracyjnych. Uruchom po zbudowaniu obu kursów."""
import html
import json
from pathlib import Path
import re

here = Path(__file__).resolve().parent
repo = here.parents[1]
dist = repo / 'dist'
frames = {}
for course in ('statystyka', 'analiza-ryzyka'):
    for path in sorted((dist / course).glob('[01][0-9]-*.html')):
        page = path.read_text().split('<template id="lc-static-content">')[1].split('</template>')[0]
        chunks = [page]
        for config in re.findall(r'data-config="([^"]+)"', page):
            if 'data-landscape' in config:
                chunks.extend(frame['svg'] for frame in json.loads(html.unescape(config))['frames'])
        for chunk in chunks:
            for svg in re.findall(r'<svg\b.*?</svg>', chunk, re.S):
                key = re.search('data-landscape="([^"]+)"', svg)
                if key and not key[1].startswith('vista-'):
                    frames[key[1]] = dict(svg=svg, href=f'{course}/{path.name}')
if len(frames) != 47:
    raise ValueError(f'Znaleziono {len(frames)} kadrów. Sprawdź aktualność dist.')
js = '\n'.join((repo / 'shared/illustrations' / (f+'.js')).read_text() for f in
               ['posters','arcade','isometric','jrpg','assets','frames'])
proto = repo / 'shared/prototypy'
js += '\n' + (repo/'statystyka/R/story_art.js').read_text()
js += '\n' + (proto/'art.js').read_text() + '\n' + (proto/'panoramas.js').read_text().split('const flyingBomb')[0]
js += '\n' + (proto/'factory.js').read_text()
js += '\nfunction riskOpening' + (proto/'risk-scenes.js').read_text().split('function riskOpening')[1]
links = {p.parent.name + '/' + p.name[:2]:p.relative_to(dist).as_posix()
         for p in dist.glob('*/[01][0-9]-*.html')}
js += '\nconst links=' + json.dumps(links) + ';'
out = dist / 'kadry.html'
out.write_text((here/'frames.html').read_text() + '<script>\n'+js+'\nconst frames=' +
               json.dumps(frames,ensure_ascii=False).replace('</script','<\\/script') +
               ';\n' + (here/'frames-gallery.js').read_text() + '</script></body></html>')
print(out, len(frames))
