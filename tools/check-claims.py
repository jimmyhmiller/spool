#!/usr/bin/env python3
"""Whether src/compiler/namespace.coil claims a class for a Clojure namespace that
src/rt/natives.coil lists as the runtime's own. Exits with 1 if it does."""
import pathlib, re, sys
src = pathlib.Path(__file__).resolve().parent.parent / 'src'
text = (src / 'rt/natives.coil').read_text()
packages = re.findall(r'"([^"]*)"', text[text.index('(const PACKAGES'):text.index(';;; Whether a text of words')])
own = {f'{package}.{name}' for package, names in zip(packages[::2], packages[1::2]) for name in names.split()}
both = [f'{space} claims {name}' for space, names in re.findall(r'prov/core! "([^"]+)" "([^"]+)"', (src / 'compiler/namespace.coil').read_text())
        for name in names.split() if name in own]
print(*both, sep='\n', end='\n' if both else '')
sys.exit(1 if both or len(own) < 400 else 0)
