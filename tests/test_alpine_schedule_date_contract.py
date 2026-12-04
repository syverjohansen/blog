import importlib.util
import tempfile
import unittest
from datetime import date
from pathlib import Path
import polars as pl

SOURCE = Path(__file__).resolve().parents[1] / 'pipelines/alpine_snapshot.py'
spec = importlib.util.spec_from_file_location('schedule_snapshot', SOURCE)
module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(module)

class ScheduleDateContract(unittest.TestCase):
    def test_schedule_us_and_iso_survive_parquet_materialization(self):
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)
            path = root / 'races.csv'
            path.write_text('Date,Sex\n12/04/2026,M\n2026-12-04,L\n12/04/26,M\n04/12/2026,L\n')
            frame = module.read_source(path)
            self.assertEqual(frame['Date'].to_list(), [date(2026,12,4)]*3+[date(2026,4,12)])
            frame.write_parquet(root/'schedule.parquet')
            pl.read_parquet(root/'schedule.parquet').write_csv(root/'materialized.csv')
            self.assertEqual((root/'materialized.csv').read_text().splitlines()[1], '2026-12-04,M')
            for bad in ('not-a-date', '13/04/2026', ''):
                path.write_text('Date,Sex\n'+bad+',M\n')
                with self.assertRaises(module.SnapshotError): module.read_source(path)

    def test_history_reader_keeps_existing_polars_date_behavior(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d)/'men_chrono.csv'
            path.write_text('Date,ID\n12/04/2026,1\n12/03/2026,2\n')
            expected = pl.read_csv(path, infer_schema_length=None, try_parse_dates=True, null_values=['','NA','N/A'])
            self.assertTrue(module.read_source(path).equals(expected))

if __name__ == '__main__': unittest.main()
