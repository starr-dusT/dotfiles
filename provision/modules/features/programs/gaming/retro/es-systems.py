"""Build an ES-DE custom es_systems.xml that changes the default emulator of some systems.

ES-DE launches a system's first <command>, so each system named in the overrides
file is copied from the bundled es_systems.xml with the chosen command moved first.
Fails if a system or command label no longer exists in the bundled file.

Usage: es-systems.py <bundled es_systems.xml> <overrides.json> <output>
"""

import json
import sys
import xml.etree.ElementTree as ET

bundled, overrides_path, output = sys.argv[1:]
overrides = json.load(open(overrides_path))

systems = {s.findtext("name"): s for s in ET.parse(bundled).getroot()}
out = ET.Element("systemList")

for name, label in overrides.items():
    if name not in systems:
        sys.exit(f"es-systems: system '{name}' not found in bundled es_systems.xml")
    system = systems[name]
    commands = system.findall("command")
    chosen = next((c for c in commands if c.get("label") == label), None)
    if chosen is None:
        labels = ", ".join(c.get("label") for c in commands)
        sys.exit(f"es-systems: '{label}' is not a command of '{name}' (have: {labels})")
    first = list(system).index(commands[0])
    system.remove(chosen)
    system.insert(first, chosen)
    out.append(system)

ET.indent(out)
ET.ElementTree(out).write(output, encoding="unicode", xml_declaration=True)
