"""Independent fictional-data mechanics, provenance and schema checks (Python + openpyxl)."""
import csv, collections, hashlib, tempfile, shutil, subprocess, sys, statistics
from pathlib import Path
from openpyxl import load_workbook
ROOT=Path(__file__).resolve().parents[1]
NAMES=['tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv','complete_suite/tests/Synthetic_Verification_Master.xlsx']
def read(name):
    with (ROOT/name).open(newline='',encoding='utf-8') as f:return list(csv.DictReader(f))
def main():
    w=read(NAMES[0]);assert len(w)==18
    assert len({r['participant'] for r in w})==18
    assert all(r['participant'].startswith('FICTION-LEGACY-') for r in w)
    assert {r['participant_number'] for r in w}=={str(i) for i in range(301,319)}
    assert collections.Counter(r['psy_group'] for r in w)=={'1':9,'2':9}
    assert all(r['screen_pass']=='yes' and r['color_recognition']=='amber' for r in w)
    assert sum(r['driving_status']=='9' for r in w)==1
    thresholds=[19,72,43,91,28,64,35,85,51,16,78,39,57,94,24,69,48]
    contrasts=[[] for _ in range(5)]
    for i,row in enumerate(w,1):
        summaries=[]
        for c in 'RG':
            values=[int(row[f'{c}{j:02d}_intended_pumps']) for j in range(1,18)]
            assert all(1<=v<=96 for v in values)
            assert values==[9+(i*17+j*13+(i*7+j*3+5 if c=='R' else 0))%79 for j in range(1,18)]
            burst=[v>=t for v,t in zip(values,thresholds)]
            summaries.append([statistics.mean(values),sum(v*11 for v,b in zip(values,burst) if not b),sum(burst),statistics.mean(min(v,t) for v,t in zip(values,thresholds)),statistics.stdev(values)])
        for out,a,b in zip(contrasts,*summaries):out.append(a-b)
    assert all(statistics.stdev(x)>0 for x in contrasts)
    wb=load_workbook(ROOT/NAMES[-1],read_only=False,data_only=True)
    assert wb.sheetnames==['Final_Decisions','Verified_Balloons'] and not wb._external_links
    assert all(s.sheet_state=='visible' for s in wb)
    assert wb.properties.creator=='BART fictional fixture generator'
    f=list(wb.worksheets[0].values)[1:];v=list(wb.worksheets[1].values)[1:]
    assert len(f)==21 and len(v)==462 and sum(bool(r[3]) for r in f)==17
    assert len({r[:3] for r in v})==462
    assert {r[2] for r in f}=={'DEMO_A','DEMO_B','demo_c','D.E.M.O_A'}
    for i,c,j,p,a,b,rt,period,exposure in v:
        offset=int(c=='red')
        t=17+(i*3+j*11+offset*13)%48
        assert p==10+(i*13+j*7+offset*(9+i*5))%47
        assert rt==860+(i*71+j*163+offset*(i*83+j*37))%2700
        assert a==min(p,t) and b==int(p>=t) and rt>0
        assert period==(1 if (i%2==0 and c=='gray') or (i%2==1 and c=='red') else 2)
        assert exposure==(period-1)*11+j
    assert {r[0] for r in f if not r[3]}=={4,9,15,20}
    assert collections.Counter((r[0],r[1]) for r in v)=={(i,c):11 for i in range(1,22) for c in ('gray','red')}
    with tempfile.TemporaryDirectory() as td:
        d=Path(td);(d/'tools').mkdir();(d/'tests/fixtures/compatibility_paired').mkdir(parents=True);(d/'complete_suite/tests').mkdir(parents=True)
        shutil.copyfile(ROOT/'tools/generate_fictional_fixtures.py',d/'tools/generate_fictional_fixtures.py')
        for _ in range(2):
            subprocess.run([sys.executable,str(d/'tools/generate_fictional_fixtures.py')],check=True)
            assert all((d/n).read_bytes()==(ROOT/n).read_bytes() for n in NAMES), 'Fixture regeneration differs; inspect generator or openpyxl version'
    print('FICTIONAL DATA MECHANICS, WORKBOOK METADATA AND TWO EXACT REGENERATIONS PASS')
if __name__=='__main__':main()
