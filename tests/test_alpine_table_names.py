"""Read-only published-reference presentation checks; no data export or rating run."""
import json,subprocess,unittest
from pathlib import Path

class AlpineTableNamesTests(unittest.TestCase):
    def test_actual_61_rows_canonical_profiles_and_actual_page_callback(self):
        repo=Path(__file__).resolve().parents[1]
        def original(path):return json.loads((repo/path).read_bytes())
        data={'rows':original('static/python/alpine/excel365/L/2027/race_5.json'),'profiles':original('static/python/alpine/excel365/L/skier_info.json')}
        result=subprocess.run(['node',str(Path(__file__).with_name('alpine-six-column-names.node.cjs'))],input=json.dumps(data),text=True,capture_output=True,check=True)
        self.assertIn('PASS actual61/sixcolumns',result.stdout)
