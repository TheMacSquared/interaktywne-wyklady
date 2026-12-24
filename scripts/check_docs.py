"""Check repository Markdown inline links, heading anchors and lecture lists."""
import re
import subprocess
from pathlib import Path
from urllib.parse import unquote, urlsplit

ROOT = Path(__file__).resolve().parents[1]
LINK = re.compile(r'\]\(([^\s)]+)\)')
ROW = re.compile(r'^\|\s*(\d{2})\s*\|\s*\[[^]]+\]\(([^)]+)\)', re.M)


def anchors(path):
    for line in path.read_text(encoding="utf-8").splitlines():
        heading = re.match(r'^#{1,6}\s+(.+)', line)
        if heading:
            yield re.sub(r'[^\w -]', '', heading[1].lower()).strip().replace(' ', '-')


def check_links(path):
    fence = None
    for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        marker = line.lstrip()[:3]
        if marker in ('~~~', '```'):
            if not fence or fence == marker:
                fence = None if fence else marker
            continue
        if fence:
            continue
        for link in LINK.findall(line):
            url = urlsplit(link)
            if url.scheme or url.netloc:
                continue
            target = path.parent / unquote(url.path) if url.path else path
            if not target.exists() or (
                url.fragment and target.suffix == '.md'
                and unquote(url.fragment) not in anchors(target)
            ):
                yield f'{path.relative_to(ROOT)}:{number} — błędny odnośnik {link}'


def main():
    files = subprocess.check_output(
        ['git', 'ls-files', '-z', '--cached', '--others', '--exclude-standard', '*.md'],
        cwd=ROOT, text=True
    ).split('\0')
    docs = [ROOT / name for name in files if name]
    errors = [error for path in docs if path.is_file() for error in check_links(path)]
    for course in ('statystyka', 'analiza-ryzyka', 'algebra-liniowa', 'analiza-matematyczna'):
        folder = ROOT / course
        names = sorted(app.parent.name for app in folder.glob('*/app.R'))
        expected = [(name[:2], name + '/') for name in names]
        actual = ROW.findall((folder / 'README.md').read_text(encoding='utf-8'))
        if actual != expected:
            errors.append(f'{course}/README.md — sprawdź numery, foldery i kolejność wykładów. '
                          f'Oczekiwano {expected}, znaleziono {actual}.')
        print(f'{course} — {len(names)} wykładów')
    for error in errors:
        print(error)
    print(f'Pliki Markdown — {len(docs)}, błędy — {len(errors)}')
    return int(bool(errors))


if __name__ == '__main__':
    raise SystemExit(main())
