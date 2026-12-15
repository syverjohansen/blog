"""Production site workflows must install rendering dependencies before tests."""
from pathlib import Path
import re
import unittest
ROOT=Path(__file__).resolve().parents[1]
WORKFLOWS=('alpine-site-data-update.yml','cross-country-site-data-update.yml',
           'biathlon-site-data-update.yml','ski-jumping-site-data-update.yml')
class RenderDependencies(unittest.TestCase):
 def assert_ready(self,source):
  steps=re.split(r'(?m)^      - ',source)[1:]
  hugo=[(i,s) for i,s in enumerate(steps) if 'uses: peaceiris/actions-hugo@v3' in s]
  tests=[i for i,s in enumerate(steps) if s.startswith('name: Run complete blog test suite\n')]
  self.assertEqual(len(hugo),1);self.assertEqual(len(tests),1)
  i,step=hugo[0];self.assertLess(i,tests[0])
  def condition(block):
   m=re.search(r'(?ms)^        if:(.*?)(?=^        (?:uses|with|working-directory|run):)',block)
   return ' '.join(m[1].split()) if m else None
  if condition(step) is not None:self.assertEqual(condition(step),condition(steps[tests[0]]))
  self.assertIn('hugo-version: "0.134.1"',step);self.assertIn('extended: true',step)
 def test_real_workflows(self):
  for name in WORKFLOWS:
   with self.subTest(workflow=name):self.assert_ready((ROOT/'.github/workflows'/name).read_text())
 def test_late_hugo_is_rejected(self):
  with self.assertRaises(AssertionError):self.assert_ready('      - name: Run complete blog test suite\n        run: test\n      - name: Set up Hugo\n        uses: peaceiris/actions-hugo@v3\n        with:\n          hugo-version: "0.134.1"\n          extended: true\n')
 def test_conditional_hugo_is_rejected(self):
  with self.assertRaises(AssertionError):self.assert_ready('      - name: Set up Hugo\n        if: false\n        uses: peaceiris/actions-hugo@v3\n        with:\n          hugo-version: "0.134.1"\n          extended: true\n      - name: Run complete blog test suite\n        run: test\n')
if __name__=='__main__':unittest.main()
