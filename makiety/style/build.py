"""python3 makiety/style/build.py — samodzielny podgląd, bez zmian w kursach."""
import re
from pathlib import Path

here = Path(__file__).resolve().parent
repo = here.parents[1]
out = repo / 'dist' / 'style.html'
out.parent.mkdir(exist_ok=True)
files = ['statystyka/R/story_art.js', 'shared/prototypy/art.js',
         'shared/prototypy/risk.js', 'shared/prototypy/factory.js',
         'shared/prototypy/panoramas.js', 'shared/illustrations/posters.js', 'makiety/style/editorial.js',
         'shared/illustrations/isometric.js', 'shared/illustrations/jrpg.js',
         'shared/illustrations/arcade.js', 'makiety/style/draw.js', 'makiety/style/gallery.js']
js = '\n;\n'.join((repo / f).read_text(encoding='utf8') for f in files)
# Podgląd nie zmienia preferencji zapamiętanej w przeglądarce.
links = []
styles = {'A':'Oryginalny', 'B':'Retro Scientific', 'E':'Pixel Art', 'F':'Izometryczne RPG', 'G':'JRPG 16-bit'}
for course, name in [('statystyka','Statystyka'), ('analiza-ryzyka','Analiza ryzyka')]:
    rows = []
    for page in sorted((out.parent / course).glob('[01][0-9]-*.html')):
        with page.open(encoding='utf8') as stream:
            title = re.search('<title>(.*?)</title>', stream.read(65536))
        if not title:
            continue
        buttons = ''.join(f'<a href="{course}/{page.name}?grafika={key}" title="{label}" aria-label="{name} {page.name[:2]}, {label}">{key}</a>'
                          for key, label in styles.items())
        rows.append(f'<div class="row"><span>{title[1]}</span><div>{buttons}</div></div>')
    if rows:
        links.append(f'<section><h2>{name}</h2>{"".join(rows)}</section>')
html = (here / 'index.html').read_text(encoding='utf8')
if links:
    html = html.replace('<!-- lectures -->', '<details id="wyklady"><summary>Otwórz wykład w wybranym stylu</summary>'
                        + '<p>' + ' · '.join(f'{k} {v}' for k,v in styles.items()) + '</p>'
                        + '<div class="courses">' + ''.join(links) + '</div></details>')
out.write_text(html +
               '<script>\n' + js + '\n</script></body></html>', encoding='utf8')
print(out)
