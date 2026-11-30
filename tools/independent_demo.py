"""Independent fictional protocols. No existing input or profile is read.
Generate to a fresh directory only; run three raw adapters with --rscript.
All generated data/configs/outputs are disposable, not tracked source.
"""
from pathlib import Path
import argparse, csv, json, math, random, subprocess, hashlib

CONDITIONS=('steady','variable')

def write_csv(path, rows):
    with path.open('w', encoding='utf-8', newline='') as f:
        w=csv.DictWriter(f,fieldnames=list(rows[0]),lineterminator='\n');w.writeheader();w.writerows(rows)

def read_csv(path):
    with path.open(encoding='utf-8-sig',newline='') as f:return list(csv.DictReader(f))

def generate(root):
    root.mkdir(parents=True,exist_ok=False)
    cases=[]
    for name,paired,actual,n,k,cap,rate in [('fictional_wide',True,False,14,9,72,7),('fictional_long',False,False,20,7,56,3),('fictional_actual',False,True,22,8,64,9)]:
        rng=random.Random(619431 + n*17 + k)
        d=root/name;d.mkdir();profile=d/'profile';profile.mkdir();out=d/'results'
        raw=[];oracle=[]
        fixed={c:[rng.randint(15,cap-4) for _ in range(k)] for c in CONDITIONS}
        source=dict(format='wide' if paired else 'long',path=str(d/(name+'.csv')),id_column='session_key',order_column='allocation',group_labels={'A':'Steady first' if paired else 'Steady only','B':'Variable first' if paired else 'Variable only'},order_conditions={'A':list(CONDITIONS) if paired else ['steady'],'B':list(reversed(CONDITIONS)) if paired else ['variable']})
        if paired:source['templates']={c:[c+'_choice_%02d'] for c in CONDITIONS}
        else:source['long_columns']=dict(condition='arm',trial='round_index',response='response_count',period='visit_block',threshold='burst_at',decision_ms='latency_ms',exploded='burst_flag',earned_cents='reward_minor')
        for i in range(n):
            code='A' if i%2==0 else 'B';key=f'FICTION-{name}-{i+1:03d}'
            metadata=dict(session_key=key,allocation=code,practice_band=['none','occasional','frequent'][i%3],session_slot=['morning','afternoon'][i//2%2],understood='pass',years=20+(i*7)%46)
            wide=dict(metadata)
            for period,c in enumerate(source['order_conditions'][code],1):
                for j in range(1,k+1):
                    threshold=fixed[c][j-1] if paired else rng.randint(12,cap-3)
                    target=rng.randint(8,cap-5);burst=int(target>=threshold);executed=min(target,threshold);earned=0 if burst else executed*rate
                    if paired:wide[f'{c}_choice_{j:02d}']=target
                    else:raw.append(dict(metadata,arm=c,round_index=j,response_count=executed if actual else target,visit_block=period,burst_at=threshold,latency_ms=rng.randint(650,3900),burst_flag=burst,reward_minor=earned))
                    oracle.append(dict(participant_number=key,condition=c,trial=j,period=period,threshold=threshold,intended_pumps='' if actual else target,actual_pumps=executed,exploded=burst,earned_cents=earned,overall_exposure=(period-1)*k+j))
            if paired:raw.append(wide)
        input_path=d/(name+'.csv');write_csv(input_path,raw);write_csv(d/'oracle.csv',oracle)
        outcomes=['earned_dollars','actual_mean','explosion_rate'] if actual else ['explosion_rate','intended_mean','earned_dollars']
        # New experiment uses a comprehension gate and practice/slot descriptors, no color recall, roster or original survey codes.
        configs=dict(experiment=dict(source=source,design=dict(type='within' if paired else 'between',condition_names=list(CONDITIONS),trials_per_condition=k,min_target=1,max_target=cap),mechanics=dict(response_type='actual' if actual else 'intended',threshold_source='fixed' if paired else 'column',fixed_thresholds=fixed if paired else [],threshold_triggers_burst=True,include_burst_pump_in_actual=True,cents_per_pump=rate,burst_payout_cents=0)),survey=dict(eligibility={'understood':['pass']},fields={'age':{'column':'years'},'practice':{'column':'practice_band'},'slot':{'column':'session_slot'}}),processing=dict(output_directory=str(out),participant_number_column='session_key',require_participant_number=True,require_complete=True,require_known_group=True,require_eligible=True,require_color_recall=False,exclude_dishonest=False,exclude_duplicate_ids=True,manual_exclude_ids=[],save_original=True,save_processed=True,save_analyzed=True,save_csv=True,read_experiment_logs=False,save_participant_calculation_audit=True),analysis=dict(sample_status='testing',enable_inference=False,allow_provisional_tests=False,contrasts=[dict(name='variable_minus_steady',treatment='variable',control='steady')],primary_alternative='two.sided',confidence_level=.95,minimum_n=4,secondary_adjustment='holm',wilcoxon_sensitivity=True,outcomes=[dict(name=o,primary=i==0) for i,o in enumerate(outcomes)],aggregate_reporting=dict(enabled=True,by_assigned_group=True,separate_workbooks=True,output_mode='aggregates_only'),demographics=dict(age_breaks=[18,30,45,66,126],age_column='age',include_age_groups=True,omnibus_enabled=False),demographic_exploration=dict(enabled=False),exploratory_correlations=dict(enabled=False),associations=dict(enabled=False),regressions=dict(enabled=False)),figures_tables=dict(tables=dict(csv=True,xlsx=True,png=False,docx=False,enabled=['cohort_flow','outcome_descriptives','primary_secondary_tests','trial_descriptives','experiment_overall']),figures=dict(png=True,svg=False,dpi=120,width=7,height=4,base_font_size=12,enabled=['bar_mean_se','condition_violin','secondary_actual_mean','secondary_earned_dollars']),colors=dict(intervention='#197C89',control='#C39237',soft='#E8E7E3'),organization=dict(archive_previous_assets=True)),preflight=dict(mode='interactive',allow_automatic=True,exclude_mechanical_mismatches=True,show_color_responses_at_start=False,add_verified_categories_to_demographics=False),identity=dict(enabled=False),methods=dict(enabled=True,simulation=dict(enabled=False)),reporting=dict(enabled=True,report_directory='00_OPEN_RESULTS',retain_detailed_audit=True),publication=dict(enabled=True,styles=['bar'],combinations=False,secondary_panels=False,all_outcome_panels=False,selected_panels=False,expanded_cohorts=False,exploratory=False,diagnostics=True,shareable_candidate=False,export_packages=False,simulation=False,colors=dict(control='#C39237',treatment='#197C89')))
        for part,config in configs.items():(profile/(part+'.yml')).write_text(json.dumps(config,indent=2)+'\n',encoding='utf-8')
        cases.append(dict(name=name,input=input_path,profile=profile,out=out/name,oracle=d/'oracle.csv',participants=n,rows=len(raw),trials=len(oracle),actual=actual))
    return cases

def verify(case):
    name=case['name'];out=case['out'];audit=out/'audit';observed=read_csv(audit/f'Balloon_Math_Audit_{name}.csv');expected=read_csv(case['oracle'])
    key=lambda r:(r['participant_number'],r['condition'],int(r['trial']))
    got={key(r):r for r in observed};ref={key(r):r for r in expected}
    assert len(got)==len(observed)==len(ref)==len(expected)==case['trials'] and got.keys()==ref.keys(), 'Trial keys/count mismatch'
    for k,want in ref.items():
        for field in ('period','threshold','intended_pumps','actual_pumps','exploded','earned_cents','overall_exposure'):
            x,y=got[k][field],want[field]
            assert (x in ('','NA') if y=='' else math.isclose(float(x),float(y),rel_tol=0,abs_tol=1e-9)), (name,k,field,x,y)
    flow=read_csv(audit/f'Cohort_Flow_{name}.csv');assert len(flow)==case['participants'] and all(r['include']=='TRUE' for r in flow), 'Cohort mismatch'
    participants=read_csv(audit/f'Participant_Calculations_{name}.csv');assert len(participants)==case['participants']
    for p in participants:
        for c in CONDITIONS:
            rows=[r for r in expected if r['participant_number']==p['participant_number'] and r['condition']==c]
            for metric,values in [('actual_mean',[float(r['actual_pumps']) for r in rows]),('earned_dollars',[float(r['earned_cents'])/100 for r in rows]),('explosion_rate',[float(r['exploded']) for r in rows])]:
                val=p[c+'_'+metric];target=sum(values) if metric=='earned_dollars' else sum(values)/len(values) if values else None
                assert (val in ('','NA') if not rows else math.isclose(float(val),target,abs_tol=1e-8,rel_tol=0)),(name,p['participant_number'],c,metric,val,target)
    assert (out/'00_RESULTS').is_dir(), 'Results folder missing'
    assert any((out/'figures').rglob('*.png')), 'No rendered figure'
    print(f'INDEPENDENT DEMO PASS: {name}: {case["participants"]} participants; {case["trials"]} trial oracles',flush=True)

def main():
    parser=argparse.ArgumentParser();parser.add_argument('--output',required=True,type=Path);parser.add_argument('--rscript',type=Path);a=parser.parse_args();root=a.output.resolve();repo=Path(__file__).resolve().parents[1]
    cases=generate(root);results=[]
    for case in cases:
        record=dict(name=case['name'],participants=case['participants'],source_rows=case['rows'],trial_rows=case['trials'],input_sha256=hashlib.sha256(case['input'].read_bytes()).hexdigest(),status='GENERATED_ONLY')
        if a.rscript:
            cmd=[str(a.rscript.resolve()),'--vanilla',str(repo/'run_pipeline.R'),'--profile='+str(case['profile']),'--input='+str(case['input']),'--mode=all','--review=automatic']
            log=root/(case['name']+'.log')
            print('Running',case['name'],flush=True)
            with log.open('w',encoding='utf-8') as f:
                p=subprocess.Popen(cmd,cwd=repo,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,encoding='utf-8',errors='replace');
                for line in p.stdout:print(line,end='',flush=True);f.write(line)
                code=p.wait()
            try:
                if code:raise RuntimeError(f'R exit {code}')
                verify(case);record['status']='PASS'
            except Exception as e:record.update(status='FAIL',detail=str(e));print(record,flush=True)
        results.append(record);(root/'DEMO_RECEIPT.json').write_text(json.dumps(results,indent=2)+'\n',encoding='utf-8')
    if any(r['status']=='FAIL' for r in results):raise SystemExit(1)
if __name__=='__main__':main()
