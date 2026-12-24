"""Uruchom python3 makiety/podglad.py, aby zbudować samodzielny podgląd."""
from pathlib import Path
here = Path(__file__).resolve().parent
shared = here.parent / 'shared'
css = (shared / 'shared_styles.css').read_text()
css = css[css.index('.lc-fs-tex {'):css.index('@media print', css.index('.lc-fs-tex {'))]
html = (here / 'widgety.html').read_text()
html = html.replace('<link rel="stylesheet" href="lab.css">', '<style>'+css+(here/'lab.css').read_text()+'</style>')
for name in ['../shared/lc_formula_steps.js','lab.js']:
    html = html.replace(f'<script src="{name}"></script>', '<script>'+(here/name).read_text()+'</script>')
out = here.parent / 'dist' / 'widgety.html'
out.parent.mkdir(exist_ok=True)
out.write_text(html)
sliders = (here / 'suwaki.html').read_text()
sliders = sliders.replace('<link rel="stylesheet" href="regresja.css">', '<style>' + (here / 'regresja.css').read_text() + '</style>')
sliders = sliders.replace('<script src="regresja.js"></script>', '<script>' + (here / 'regresja.js').read_text() + '</script>')
(out.parent / 'suwaki.html').write_text(sliders)
(out.parent / 'beta.html').write_bytes((here / 'beta.html').read_bytes())
(out.parent / 'pola.html').write_bytes((here / 'pola.html').read_bytes())
