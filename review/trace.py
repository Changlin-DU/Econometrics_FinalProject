"""Run from FinalProject with python3 review/trace.py. Read only aggregate inputs and write counts."""
from pathlib import Path
import csv, collections
root = Path.home()/'Desktop'/'Honor_Thesis_Data'
assert Path('final_dataset.csv').read_bytes()==(root/'task3_non_h1b_prefix_state_metrics.csv').read_bytes()
with open('final_dataset.csv') as f:
    target={(r['Year'],r['EMPLOYER_STATE'],r['PREFIX']):int(r['total_h1b_worker']) for r in csv.DictReader(f)}
counts=collections.Counter()
byyear=collections.Counter()
with open(root/'output 2'/'h1b_2015_2024_selected.csv') as f:
    rows=csv.reader(f)
    assert next(rows)==['FISCAL_YEAR','SOC_CODE','EMPLOYER_STATE','overall_wage']
    for year,soc,state,w in rows:
        counts[year,state,soc[:2]]+=1
print('Count matches',sum(counts[k]==v for k,v in target.items()))
assert all(counts[k]==v for k,v in target.items())
result=[]
for y in range(2015,2025):
    n=yearly=mid=0
    with open(root/'output'/'h1b_yearly'/('h1b_%d.csv'%y)) as f:
        rows=csv.reader(f)
        assert next(rows)[-5:]==['WAGE_RATE_OF_PAY','WAGE_UNIT_OF_PAY','PREVAILING_WAGE','PW_UNIT_OF_PAY','overall_wage']
        for r in rows:
            k=(r[0],r[7],r[3][:2])
            if k not in target:continue
            byyear[k]+=1
            n+=1
            if r[9].lower()==r[11].lower()=='year' and all(r[j] for j in (8,10,12)):
                yearly+=1
                mid+=abs((float(r[8])+float(r[10]))/2-float(r[12]))<.01
    result.append([y,n,yearly,mid])
print('Yearly files match',sum(byyear[k]==v for k,v in target.items()),result)
with open('review/wage_audit.csv','w') as f:
    writer=csv.writer(f)
    writer.writerow(['FY','Rows','Annual_both','Midpoint_matches'])
    writer.writerows(result)
