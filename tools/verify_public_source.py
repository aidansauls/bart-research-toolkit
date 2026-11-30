"""Check reviewed public source files; explicit --refresh updates only existing approved paths."""
import argparse, csv, hashlib, re, sys
from pathlib import Path, PurePosixPath
ROOT=Path(__file__).resolve().parents[1]
MANIFEST='PUBLIC_SOURCE_MANIFEST.csv'
INVENTORY='PUBLIC_SOURCE_PATHS.txt'
FIXTURES={'example_data/fictional_wide.csv','example_data/fictional_long.csv','example_data/fictional_actual.csv','tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv','complete_suite/tests/Synthetic_Verification_Master.xlsx'}
def file_path(rel):
    parts=PurePosixPath(rel).parts
    if not re.fullmatch(r'[A-Za-z0-9_.-]+(?:/[A-Za-z0-9_.-]+)*',rel) or any(x in ('.','..') for x in rel.split('/')): raise ValueError('unsafe path: '+rel)
    if any(x.lower() in {'workspace','outputs','results','study_data','study_configs','studies','local','private','.git','.bart_patch_backups'} for x in parts): raise ValueError('private path: '+rel)
    if Path(rel).suffix.lower() in {'.csv','.xlsx','.xls','.zip','.rds','.rdata','.log','.json'} and rel not in FIXTURES: raise ValueError('unapproved data type: '+rel)
    p=ROOT
    for part in parts:
        p=p/part
        if p.is_symlink() or (getattr(p.lstat(),'st_file_attributes',0)&1024): raise ValueError('link/reparse: '+rel)
    if not p.is_file(): raise ValueError('not a file: '+rel)
    return p
def main():
    ap=argparse.ArgumentParser();ap.add_argument('--refresh',action='store_true');args=ap.parse_args()
    paths=(ROOT/INVENTORY).read_text(encoding='utf-8-sig').splitlines()
    if len(paths)<100 or len({x.casefold() for x in paths})!=len(paths) or INVENTORY not in paths or MANIFEST in paths: raise ValueError('invalid inventory')
    rows=[]
    for rel in sorted(paths):
        data=file_path(rel).read_bytes();rows.append({'path':rel,'sha256':hashlib.sha256(data).hexdigest(),'bytes':str(len(data))})
    if args.refresh:
        with (ROOT/MANIFEST).open('w',newline='',encoding='utf-8') as f:
            w=csv.DictWriter(f,fieldnames=['path','sha256','bytes'],lineterminator='\n');w.writeheader();w.writerows(rows)
    else:
        with (ROOT/MANIFEST).open(encoding='utf-8-sig',newline='') as f: actual=list(csv.DictReader(f))
        if sorted(actual,key=lambda x:x['path'])!=rows: raise ValueError('manifest mismatch: review changed files before refreshing')
    print(f'PUBLIC INVENTORY {len(rows)} files: PASS (hashes only, not runtime or semantic privacy certification)')
if __name__=='__main__': main()
