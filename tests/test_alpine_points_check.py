import csv,hashlib,json,tempfile,unittest,shutil,subprocess
from pathlib import Path
from pipelines import alpine_points_check as p,alpine_hosted_inputs as h
R_AVAILABLE = bool(shutil.which("Rscript")) and subprocess.run(
 ["Rscript", "--vanilla", "-e", 'quit(status=if(requireNamespace("jsonlite",quietly=TRUE))0 else 1)'],
 capture_output=True).returncode == 0

class PointsTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name)
  self.originals={};self.candidates={};self.hashes={}
  for sex in ('M','L'):
   for role,store in [('original',self.originals),('candidate',self.candidates)]:
    path=self.root/(role+sex+'.csv');store[sex]=path
    with path.open('w',newline='') as f:
     w=csv.DictWriter(f,['Season','Race','Sex','ID','Place','Event']);w.writeheader()
     for i,place in enumerate([1,3,3,30,31,55]):w.writerow(dict(Season=2027,Race=1,Sex=sex,ID=str(i),Place=place,Event='World Cup'))
    self.hashes[role+'_'+sex]=h.hash_file(path)[0]
  self.code=Path(__file__).resolve().parents[1]/'content/post/alpine/drafts/race-picks-simulation.R';self.pin=h.hash_file(self.code)[0]
 @unittest.skipUnless(R_AVAILABLE, "Rscript/jsonlite required; dedicated CI requires this test to pass")
 def test_actual_source_mapping_on_ties_and_classified_beyond30_without_fullscript(self):
  r=p.check(self.originals,self.candidates,self.hashes,self.code,self.pin,self.code,self.pin,2027,12)
  self.assertEqual(12,r['classified_rows']);self.assertEqual(4,r['actual_classified_above30']);self.assertEqual(107,r['source_boundary_cases']);self.assertFalse(r['persisted_Points'])
 def test_changed_label_or_scope_rejects_before_R(self):
  q=self.candidates['M'];q.write_text(q.read_text().replace(',55,',',54,'));self.hashes['candidate_M']=h.hash_file(q)[0]
  with self.assertRaises(h.InputError):p.check(self.originals,self.candidates,self.hashes,self.code,self.pin,self.code,self.pin,2027,12)
 def test_persisted_Points_duplicate_or_terminal_not_accepted(self):
  path=self.candidates['M'];raw=path.read_text()
  for changed in [raw.replace('Event','Points'),raw+raw.splitlines(True)[1],raw.replace(',55,',',DNF,')]:
   path.write_text(changed)
   with self.assertRaises(h.InputError):p.labels(path,h.hash_file(path)[0],'M',2027)
 def test_stale_source_and_consumed_label_bytes_reject(self):
  with self.assertRaises(h.InputError):p.labels(self.originals['M'],'0'*64,'M',2027)
  with self.assertRaises(h.InputError):p.check(self.originals,self.candidates,self.hashes,self.code,'0'*64,self.code,self.pin,2027,12)
if __name__=='__main__':unittest.main()
