"""Evaluate the actual narrow workflow conditions with typed input contexts."""
import re
from pathlib import Path
import unittest

ROOT=Path(__file__).resolve().parents[1]
WORKFLOW=ROOT/'.github/workflows/cross-country-team-predictions.yml'
SIDE_EFFECTS=('Publish validated team predictions','Refresh combined Race Picks',
              'Continue with weekend and Tour predictions','Continue with Monday weekly recap')
MODEL_STEPS=('Build, validate, and predict team events','Convert workbooks to Hugo JSON',
             'Validate JSON and build publication post')


def step_blocks(text):
    matches=list(re.finditer(r'^      - name: (.+)$',text,re.M))
    return {m.group(1):text[m.start():matches[i+1].start() if i+1<len(matches) else len(text)]
            for i,m in enumerate(matches)}


def condition(block):
    lines=re.findall(r'^        if: (.+)$',block,re.M)
    if len(lines)!=1:raise AssertionError('expected one workflow condition')
    return lines[0]


def enabled(expression, *, event='workflow_dispatch', publish=True, chain=True, team='true', success=True):
    # Only the literal grammar used by this workflow, not arbitrary Python/GHA code.
    if not success:return False  # Preserve Actions' implicit success() guard.
    context={'github.event_name':event,'inputs.publish_predictions':publish,
             'inputs.continue_prediction_chain':chain,'steps.detect.outputs.has_team_event':team}
    tokens=re.findall(r"'[^']*'|[A-Za-z_][A-Za-z_0-9.]*|==|!=|&&|\|\||[()]",expression)
    out=[]
    for token in tokens:
        if token in context:out.append(repr(context[token]))
        elif token in {'&&','||'}:out.append({'&&':'and','||':'or'}[token])
        elif token in {'true','false'}:out.append({'true':'True','false':'False'}[token])
        elif token.startswith("'") or token in {'==','!=','(',')'}:out.append(token)
        else:raise AssertionError('unsupported workflow expression token: '+token)
    return bool(eval(' '.join(out),{'__builtins__':{}},{}))


class TeamPublicationToggleTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text=WORKFLOW.read_text();cls.steps=step_blocks(cls.text)
    def test_explicit_boolean_input_defaults_to_existing_publication(self):
        block=self.text.split('      publish_predictions:\n',1)[1].split('      continue_prediction_chain:',1)[0]
        self.assertIn('default: true',block);self.assertIn('type: boolean',block)
        self.assertIn('required: true',block)
    def test_manual_false_runs_models_and_validation_but_no_publication_or_chains(self):
        for name in SIDE_EFFECTS:self.assertFalse(enabled(condition(self.steps[name]),publish=False),name)
        for name in MODEL_STEPS:self.assertTrue(enabled(condition(self.steps[name]),publish=False),name)
        retained=self.steps['Retain team prediction evidence']
        self.assertIn("if: always() && steps.detect.outputs.has_team_event == 'true'",retained)
        self.assertNotIn('publish_predictions',retained)
        self.assertIn('cross_country_team_publication build',self.steps['Validate JSON and build publication post'])
        self.assertIn('--model-receipt',self.steps['Validate JSON and build publication post'])
    def test_manual_true_and_scheduled_events_preserve_publisher(self):
        for name in SIDE_EFFECTS:
            self.assertTrue(enabled(condition(self.steps[name]),publish=True,chain=True),name)
            self.assertTrue(enabled(condition(self.steps[name]),event='schedule',publish=None,chain=True),name)
    def test_chain_false_is_independent_of_publication_true(self):
        for name in SIDE_EFFECTS[:2]:self.assertTrue(enabled(condition(self.steps[name]),publish=True,chain=False))
        for name in SIDE_EFFECTS[2:]:self.assertFalse(enabled(condition(self.steps[name]),publish=True,chain=False))
    def test_failed_and_partial_runs_do_not_gain_a_publication_bypass(self):
        for name in SIDE_EFFECTS:
            self.assertFalse(enabled(condition(self.steps[name]),success=False),name)
        for name in SIDE_EFFECTS[:2]:self.assertFalse(enabled(condition(self.steps[name]),team='false'))
        # Every remote side effect lives in one of the four gated step blocks.
        remote=[name for name,block in self.steps.items()
                if 'git push origin HEAD:main' in block or 'gh workflow run ' in block]
        self.assertEqual(set(remote),set(SIDE_EFFECTS))

if __name__=='__main__':unittest.main()
