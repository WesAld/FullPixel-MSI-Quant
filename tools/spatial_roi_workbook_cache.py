"""Populate formula result caches, not formula definitions. Excel recalculates on open.
Only the newly exported workbook is rewritten; source workbooks are never opened.
"""
import argparse
import json
import os
import re
import posixpath
from pathlib import Path
import tempfile
from lxml import etree as ET
import zipfile

def populate(path, values):
    ns = {'s': 'http://schemas.openxmlformats.org/spreadsheetml/2006/main'}
    with zipfile.ZipFile(path) as src:
        parts = {n: src.read(n) for n in src.namelist()}
    for index, cells in values.items():
        part = f'xl/worksheets/sheet{index}.xml'
        root = ET.fromstring(parts[part])
        found = set()
        for cell in root.findall('.//s:sheetData/s:row/s:c', ns):
            key = cell.get('r')
            if key not in cells:
                continue
            if cell.find('s:f', ns) is None:
                raise ValueError(f'Cache target is not a formula: {part}!{key}')
            v = cell.find('s:v', ns)
            if v is None:
                v = ET.SubElement(cell, '{'+ns['s']+'}v')
            value = cells[key]
            if value is None or value == '':
                cell.set('t', 'str'); v.text = ''
            elif isinstance(value, str):
                cell.set('t', 'str'); v.text = value
            else:
                cell.pop('t', None) if hasattr(cell, 'pop') else cell.attrib.pop('t', None)
                v.text = repr(value)
            found.add(key)
        if found != set(cells):
            raise ValueError('Missing formula cache targets')
        # openxlsx's optional dimension defaults to A1; declare the real range.
        max_row = max_col = 1
        for cell in root.findall('.//s:sheetData/s:row/s:c', ns):
            match = re.fullmatch(r'([A-Z]+)([0-9]+)', cell.get('r', ''))
            if match:
                col = 0
                for letter in match[1]: col = col * 26 + ord(letter) - 64
                max_col = max(max_col, col); max_row = max(max_row, int(match[2]))
        col_label = ''
        while max_col:
            max_col, remainder = divmod(max_col - 1, 26)
            col_label = chr(65 + remainder) + col_label
        dimension = root.find('s:dimension', ns)
        if dimension is None:
            dimension = ET.Element('{'+ns['s']+'}dimension'); root.insert(0, dimension)
        dimension.set('ref', f'A1:{col_label}{max_row}')
        parts[part] = ET.tostring(root, encoding='utf-8', xml_declaration=True)
    # openxlsx can emit unused drawing/VML relationships without those parts.
    # Remove only orphan relationships; never remove a referenced scientific object.
    rel_ns = {'p': 'http://schemas.openxmlformats.org/package/2006/relationships'}
    office_ns = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships'
    for rel_part in [n for n in parts if n.endswith('.rels')]:
        rel_root = ET.fromstring(parts[rel_part])
        owner = rel_part.replace('/_rels/', '/')[:-5] if '/_rels/' in rel_part else ''
        owner_root = ET.fromstring(parts[owner]) if owner in parts else None
        used = {value for node in owner_root.iter() for key, value in node.attrib.items()
                if key.startswith('{'+office_ns+'}')} if owner_root is not None else set()
        for rel in list(rel_root):
            if rel.get('TargetMode') == 'External': continue
            target = rel.get('Target', '')
            resolved = target.lstrip('/') if target.startswith('/') else posixpath.normpath(posixpath.join(posixpath.dirname(owner), target))
            if resolved not in parts:
                if rel.get('Id') in used:
                    raise ValueError(f'Missing referenced workbook part: {resolved}')
                rel_root.remove(rel)
        parts[rel_part] = ET.tostring(rel_root, encoding='utf-8', xml_declaration=True)
    root = ET.fromstring(parts['xl/workbook.xml'])
    calc = root.find('s:calcPr', ns)
    if calc is None:
        calc = ET.SubElement(root, '{'+ns['s']+'}calcPr')
    calc.set('calcMode', 'auto'); calc.set('fullCalcOnLoad', '1'); calc.set('forceFullCalc', '1')
    parts['xl/workbook.xml'] = ET.tostring(root, encoding='utf-8', xml_declaration=True)
    fd, temporary = tempfile.mkstemp(suffix='.xlsx', dir=Path(path).parent)
    os.close(fd)
    try:
        with zipfile.ZipFile(temporary, 'w', compression=zipfile.ZIP_DEFLATED) as dst:
            for name, data in parts.items(): dst.writestr(name, data)
        os.replace(temporary, path)
    finally:
        if os.path.exists(temporary): os.unlink(temporary)

if __name__ == '__main__':
    p = argparse.ArgumentParser(); p.add_argument('--workbook', required=True); p.add_argument('--values', required=True)
    a = p.parse_args(); populate(a.workbook, json.loads(Path(a.values).read_text(encoding='utf-8')))
