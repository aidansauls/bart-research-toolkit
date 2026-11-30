"""Generate public fictional data from scratch. Python 3 + openpyxl. No input data."""
from pathlib import Path
import csv, io, zipfile, datetime
from openpyxl import Workbook
ROOT = Path(__file__).resolve().parents[1]

def write_csv(path, fields, rows):
    with path.open('w', newline='', encoding='utf-8') as f:
        w=csv.DictWriter(f,fieldnames=fields,lineterminator='\n'); w.writeheader();w.writerows(rows)

def generate():
    # New compatibility fixture exercises only the legacy input/output interface.
    # No earlier input file or profile is read. All values are newly authored.
    fields='participant participant_number psy_group screen_pass color_recognition completed_honestly participant_age driving_status participant_gender race_ethnicity education_completed researcher_initials participant_gender_other race_ethnicity_other education_completed_other education_field participant_age_years'.split()
    fields += [f'{c}{j:02d}_intended_pumps' for j in range(1,18) for c in 'GR']
    rows=[]
    for i in range(1,19):
        row=dict(participant=f'FICTION-LEGACY-{i:03}',participant_number=300+i,psy_group=1+(i%2),screen_pass='yes',color_recognition='amber',completed_honestly='yes',participant_age=0 if i==4 else 19+(i*13)%54,driving_status=9 if i==11 else [4,7][i%2],participant_gender=[6,8,9][i%3],race_ethnicity=[21,24,27,29][i%4],education_completed=[31,32,34,39][i%4],researcher_initials='LAB_X')
        for j in range(1,18):
            for c in 'GR':
                offset=int(c=='R')
                row[f'{c}{j:02d}_intended_pumps']=9+(i*17+j*13+offset*(i*7+j*3+5))%79
        rows.append(row)
    write_csv(ROOT/'tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv',fields,rows)
    # Independent implementation of the public R demo's fictional arithmetic contract.
    wb=Workbook();fd=wb.active;fd.title='Final_Decisions'
    fd.append(['source_row','final_participant_id','final_researcher_id','final_include','identity_justification'])
    vb=wb.create_sheet('Verified_Balloons');vb.append(['source_row','condition','trial','intended_pumps','actual_pumps','exploded','decision_ms','period','overall_exposure'])
    for i in range(1,22):
        researcher=['DEMO_A','DEMO_B','demo_c'][(i-1)%3]
        if i==19: researcher='D.E.M.O_A'
        fd.append([i,str(i),researcher,i not in (4,9,15,20),'Fictional station-label normalization' if i==19 else None])
        for c in ['gray','red']:
            period=1 if (i%2==0 and c=='gray') or (i%2==1 and c=='red') else 2
            offset=1 if c=='red' else 0
            for j in range(1,12):
                target=10+(i*13+j*7+offset*(9+i*5))%47
                threshold=17+(i*3+j*11+offset*13)%48
                rt=860+(i*71+j*163+offset*(i*83+j*37))%2700
                vb.append([i,c,j,target,min(target,threshold),int(target>=threshold),rt,period,(period-1)*11+j])
    wb.properties.creator='BART fictional fixture generator';wb.properties.lastModifiedBy='BART fictional fixture generator'
    wb.properties.created=datetime.datetime(2020,1,1);wb.properties.modified=datetime.datetime(2020,1,1)
    buf=io.BytesIO();wb.save(buf)
    # Normalize ZIP metadata and variable core modified timestamp for stable hashes.
    import re
    with zipfile.ZipFile(buf) as src, zipfile.ZipFile(ROOT/'complete_suite/tests/Synthetic_Verification_Master.xlsx','w',compression=zipfile.ZIP_DEFLATED) as dst:
        for name in sorted(src.namelist()):
            data=src.read(name)
            if name=='docProps/core.xml': data=re.sub(rb'(<dcterms:modified[^>]*>)[^<]+',rb'\g<1>2020-01-01T00:00:00Z',data)
            info=zipfile.ZipInfo(name,(2020,1,1,0,0,0));info.compress_type=zipfile.ZIP_DEFLATED;dst.writestr(info,data)
if __name__=='__main__': generate()
