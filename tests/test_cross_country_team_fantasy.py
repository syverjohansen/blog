import copy
import itertools
import unittest
from datetime import datetime, timezone
from decimal import Decimal

from pipelines.cross_country_team_fantasy import recommend
from pipelines.cross_country_fantasy_optimizer import _sex_frontier

NOW = datetime(2026,12,10,23,tzinfo=timezone.utc)

def fixture(n=7):
    selection={'selection_id':230,'takes_team_picks':True,'is_budget_enforced':True,
        'trading_open':True,'is_coed':False,'is_mixed':False,'team_captains_enabled':False,
        'takes_ranked_picks':False,'takes_precision_picks':False,'max_picks_per_gender':6,
        'trading_close':'2026-12-11T06:00:00+00:00',
        'races':[{'gender':g,'date':'2026-12-11','name':'Team Sprint','selection_id':230} for g in ['m','f']]}
    catalog=[];pools={}
    for sex,g,offset in [('M','m',100),('L','f',200)]:
        points=[];roster=[]
        for j in range(n):
            key=offset+j;name=f'Toy {key} I';member=[f'Leg {key}A',f'Leg {key}B']
            catalog.append({'athlete_id':key,'name':name,'gender':g,'is_team':True,'active':True,'price':9000+j*1000})
            points.append({'Team':name,'Leg 1':member[0],'Leg 2':member[1],'Expected Points':100-j*7})
            roster.append({'Team_Name':name,'Team_API_ID':str(key),'Is_Present':'True','Race_Date':'2026-12-11','Member_1':member[0],'Member_2':member[1]})
        pools[sex]=(points,roster)
    return dict(selection=selection,catalog=catalog,pools=pools,logical_date='2026-12-11',now=NOW)

class TeamFantasyTests(unittest.TestCase):
    def test_matches_independent_exhaustive_subsets_and_actual_maxima(self):
        f=fixture();r=recommend(**f)
        source=[]
        for sex,(points,roster) in f['pools'].items():
            for p,entry in zip(points,roster):
                price=next(c['price'] for c in f['catalog'] if c['athlete_id']==int(entry['Team_API_ID']))
                source.append((sex,int(entry['Team_API_ID']),price,Decimal(str(p['Expected Points']))))
        oracle=None
        for bits in itertools.product([False,True],repeat=len(source)):
            chosen=[row for row,b in zip(source,bits) if b]
            if any(sum(row[0]==s for row in chosen)>6 for s in ['M','L']):continue
            cost=sum(row[2] for row in chosen)
            if cost>100000:continue
            key=(-sum((row[3] for row in chosen),Decimal(0)),cost,tuple(row[1] for row in chosen))
            oracle=key if oracle is None or key<oracle else oracle
        self.assertEqual(r['expected_points'],float(-oracle[0]));self.assertEqual(r['total_price'],oracle[1])
        self.assertEqual(tuple(row['game_team_id'] for row in r['rows']),oracle[2])
        self.assertTrue(all(n<=6 for n in r['counts'].values()))

    def test_saved_catalog_placeholders_do_not_block_eligible_teams(self):
        f=fixture(2);before=recommend(**f)
        # Literal metadata shapes from the retained1540-row official catalog.
        f['catalog'] += [
            {'athlete_id':0,'name':'','gender':'f','active':False,'is_team':False,'price':224},
            {'athlete_id':-2,'name':'GERMANY II','gender':'mixed','active':False,'is_team':True,'price':1987}]
        result=recommend(**f)
        for key in ['rows','total_price','expected_points','counts','eligible_counts','omissions']:
            self.assertEqual(result[key],before[key])
        self.assertEqual(len(result['catalog_scope']['ignored_rows']),2)
        self.assertEqual(result['catalog_scope']['source_rows'],6)

    def test_active_single_sex_invalid_id_and_unknown_gender_still_fail(self):
        for bad in [0,-2,'100.1',None]:
            f=fixture(2);f['catalog'].append({'athlete_id':bad,'name':'BAD I',
                'gender':'m','active':True,'is_team':True,'price':100})
            with self.assertRaises(ValueError):recommend(**f)
        f=fixture(2);f['catalog'][0]['gender']='unknown'
        with self.assertRaises(ValueError):recommend(**f)

    def test_active_mixed_is_explicitly_outside_selection_and_booleans_are_strict(self):
        f=fixture(2)
        f['catalog'] += [{'athlete_id':-2,'name':'MIXED I','gender':'mixed',
            'active':True,'is_team':True,'price':100},
            {'athlete_id':0,'name':'NOT ACTIVE','gender':'m','active':'true','is_team':True,'price':100},
            {'athlete_id':0,'name':'NOT TEAM','gender':'m','active':True,'is_team':'true','price':100}]
        r=recommend(**f);ignored=r['catalog_scope']['ignored_rows']
        self.assertEqual([x['reason'] for x in ignored],[
            'mixed teams outside this male/female selection','not active','not a team'])
        self.assertEqual(r['counts'],{'M':2,'L':2})

    def test_six_is_maximum_not_minimum_and_no_zero_price(self):
        f=fixture(2);r=recommend(**f);self.assertEqual(r['counts'],{'M':2,'L':2})
        f['catalog'][0]['price']=0
        with self.assertRaises(ValueError):recommend(**f)

    def test_no_fuzzy_id_name_member_or_sex_binding(self):
        for key,value in [('name','Another name'),('gender','f')]:
            f=fixture(2);f['catalog'][0][key]=value
            with self.assertRaises(ValueError):recommend(**f)
        f=fixture(2);f['pools']['M'][0][0]['Leg 1']='other'
        with self.assertRaises(ValueError):recommend(**f)

    def test_unknown_game_entry_omitted_explicitly_not_zero_score(self):
        f=fixture(2);f['pools']['M'][1][0].pop('Team_API_ID')
        r=recommend(**f);self.assertEqual(len(r['omissions']),1);self.assertEqual(r['eligible_counts']['M'],1)
        self.assertEqual(r['omissions'][0]['reason'],'no game team ID')

    def test_foreign_date_unconfirmed_or_duplicate_field_fails(self):
        for key,value in [('Race_Date','2026-12-12'),('Is_Present','False')]:
            f=fixture(2);f['pools']['M'][1][0][key]=value
            with self.assertRaises(ValueError):recommend(**f)
        f=fixture(2);f['pools']['M'][0].pop()
        with self.assertRaises(ValueError):recommend(**f)

    def test_integral_csv_ids_supported_without_fractional_coercion(self):
        f=fixture(2);f['pools']['M'][1][0]['Team_API_ID']='100.0'
        self.assertTrue(recommend(**f)['rows'])
        f['pools']['M'][1][0]['Team_API_ID']='100.1'
        with self.assertRaises(ValueError):recommend(**f)

    def test_closed_wrong_game_or_deadline_fails(self):
        for key,value in [('takes_team_picks',False),('max_picks_per_gender',8),('trading_open',False)]:
            f=fixture(2);f['selection'][key]=value
            with self.assertRaises(ValueError):recommend(**f)
        f=fixture(2);f['now']=datetime(2026,12,11,6,tzinfo=timezone.utc)
        with self.assertRaises(ValueError):recommend(**f)

    def test_cli_with_saved_workbooks_and_explicit_game_constraints(self):
        try:
            from openpyxl import Workbook
        except ImportError:
            self.skipTest('openpyxl unavailable in this interpreter')
        import csv,json,subprocess,sys,tempfile
        from pathlib import Path
        from datetime import timedelta
        f=fixture(2);day=datetime.now(timezone.utc).date()+timedelta(days=1)
        for race in f['selection']['races']:race['date']=day.isoformat()
        f['selection']['trading_close']=day.isoformat()+'T06:00:00+00:00'
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);command=[sys.executable,'-m','pipelines.cross_country_team_fantasy','--logical-date',day.isoformat(),'--output-dir',str(root/'out')]
            for key in ['selection','catalog']:
                path=root/(key+'.json');path.write_text(json.dumps(f[key]));command += ['--'+key,str(path)]
            rules=root/'rules.txt';rules.write_text('100 000 fantasy dollars');command += ['--rules',str(rules)]
            for sex,prefix in [('M','men'),('L','ladies')]:
                points,roster=f['pools'][sex]
                for row in roster:row['Race_Date']=day.isoformat()
                book=Workbook();sheet=book.active;sheet.append(list(points[0]))
                for row in points:sheet.append(list(row.values()))
                path=root/(prefix+'.xlsx');book.save(path);command += ['--'+prefix+'-points',str(path)]
                path=root/(prefix+'.csv')
                with path.open('w',newline='') as handle:
                    writer=csv.DictWriter(handle,fieldnames=list(roster[0]));writer.writeheader();writer.writerows(roster)
                command += ['--'+prefix+'-roster',str(path)]
            result=subprocess.run(command,capture_output=True,text=True)
            self.assertEqual(result.returncode,0,result.stderr)
            output=json.loads((root/'out/team-fantasy.json').read_text())
            self.assertEqual(output['counts'],{'M':2,'L':2});self.assertEqual(output['budget'],100000)
            self.assertEqual(len(output['inputs']),7);self.assertTrue((root/'out/team-fantasy.md').is_file())

    def test_existing_individual_frontier_defaults_unchanged(self):
        rows=[{'price':100,'score':Decimal(i+1)} for i in range(9)]
        result=_sex_frontier(rows,objective_field='score')
        self.assertEqual(result[800].selected,tuple(range(1,9)))
        self.assertEqual(result[800].value,Decimal(44))

if __name__=='__main__':unittest.main()
