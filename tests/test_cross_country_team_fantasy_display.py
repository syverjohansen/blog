import copy
import unittest
from pipelines.cross_country_team_fantasy_display import render_lineup

class LineupDisplayTests(unittest.TestCase):
    def result(self):
        return {'budget':100000,'total_price':3000,'expected_points':25.75,
                'counts':{'M':1,'L':1},'trading_close':'2026-12-11T06:00:00+00:00',
                'rows':[{'sex':'M','team':'NORWAY I','game_team_id':101,'price':1000,'expected_points':12.25,'members':['A & B','<script>']},
                        {'sex':'L','team':'SWEDEN II','game_team_id':102,'price':2000,'expected_points':13.5,'members':['C','D']}]}
    def test_preserves_selection_and_formats_numbers_and_groups(self):
        result=self.result();before=copy.deepcopy(result);out=render_lineup(result)
        self.assertEqual(result,before)
        self.assertIn('3,000 / 100,000',out);self.assertIn('97,000',out)
        self.assertEqual(out.count('data-game-id='),2)
        self.assertIn('aria-label="Men selected teams"',out)
        self.assertIn('aria-label="Women selected teams"',out)
        self.assertIn('1,000',out);self.assertIn('13.50',out)
    def test_escapes_member_names(self):
        out=render_lineup(self.result())
        self.assertIn('A &amp; B',out);self.assertIn('&lt;script&gt;',out)
        self.assertNotIn('<script>',out)
    def test_responsive_rules_scoped_to_component(self):
        out=render_lineup(self.result())
        self.assertIn('@media(max-width:600px)',out)
        self.assertIn('.fxc-lineup th,.fxc-lineup td',out)
        self.assertIn('data-label="Price"',out)
        self.assertIn('padding:12px 14px',out)

if __name__=='__main__':unittest.main()
