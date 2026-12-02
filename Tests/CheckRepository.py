#!/usr/bin/env python3
"""Check the public source/distribution layout without a Wolfram runtime."""
from pathlib import Path
import re


def main():
    root = Path(__file__).resolve().parents[1]
    required = [
        'BaikovForge.wl', 'Kernel/init.m', 'VERSION', 'README.md',
        'QuickStart.nb', 'Usage.nb', 'LICENSE', 'CITATION.cff',
        'CHANGELOG.md', 'CONTRIBUTING.md', 'Documentation/ListAPI.md',
        'SelfTest.wls', 'Tests/README.md', 'Tests/RunTests.wls',
        'Tests/RunPublicListTests.wls', 'Tests/RunCutGramTests.wls',
        'Tests/RunLinearPropagatorsTests.wls', 'Tests/ListNotebooks.wls',
        'Examples/AdditionalExamples.nb', 'Examples/ExampleCases.wl',
        'Examples/ExampleGallery.wl', 'Examples/LinearPropagators.nb',
        'Examples/FactorizedISPs.nb', 'Examples/Cuts.nb',
        'Kernel/ISP/PROVENANCE.md', 'Kernel/ISP/ImportManifest.json',
    ]
    errors = [f'Missing file: {name}' for name in required
              if not (root / name).is_file()]
    if errors:
        raise SystemExit('\n'.join(errors))
    version = (root / 'VERSION').read_text().strip()
    citation = (root / 'CITATION.cff').read_text()
    if not re.fullmatch(r'\d+\.\d+\.\d+(?:-[\w.]+)?', version):
        errors.append('Invalid VERSION')
    if f'version: {version}\n' not in citation or 'license: MIT\n' not in citation:
        errors.append('Citation version/license differs from the package')
    license_text = (root / 'LICENSE').read_text()
    if not license_text.startswith('MIT License\n') or not all(
            name in license_text for name in ['Hjalte Frellesvig', 'Yuhang Jia']):
        errors.append('Missing MIT license or author credit')
    paths = [p for p in root.rglob('*') if p.is_file()
             and not any(part.startswith('.') or part == '__pycache__'
                         for part in p.relative_to(root).parts)]
    for path in paths:
        if path.suffix not in {'.wl', '.wls', '.wlt', '.m', '.nb', '.md', '.cff'}:
            continue
        content = path.read_text()
        if re.search(r'/(?:Users|private/tmp|var/folders)/[\w.-]', content):
            errors.append(f'Machine-specific path: {path.relative_to(root)}')
        if path.suffix == '.md':
            for target in re.findall(r'\]\(([^)]+)\)', content):
                if re.match(r'[A-Za-z][A-Za-z0-9+.-]*:', target) or target.startswith('#'):
                    continue
                if not (path.parent / target.split('#', 1)[0]).exists():
                    errors.append(f'Broken local link in {path.relative_to(root)}: {target}')
    if errors:
        raise SystemExit('\n'.join(errors))
    print(f'BaikovForge {version}: repository structure and local links passed.')


if __name__ == '__main__':
    main()
