"""Synthetic no-fit/no-R/no-real-cache controls for the opt-in smoke supervisor."""
import copy
import io
import json
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

from pipelines import paired_rank_one_event as m
from pipelines.paired_rank_geometry import paired_rank_geometry


def authority():
    return {'schema_id':m.SCHEMA,'role':m.LABEL,'event':dict(m.EVENT),
      'inputs':{name:{'path':'/retained/'+name,'sha256':digest,'bytes':10} for name,digest in m.PINNED.items()},
      'source_hashes':{name:'a'*64 for name in m.SOURCE_NAMES},'ordered_field_sha256':'b'*64,
      'r_executable':'/reviewed/Rscript','r_executable_sha256':'c'*64,'r_version':m.R_VERSION,
      'packages':dict(m.PACKAGES),'input_review_sha256':'d'*64}


def release(a):
    return {'schema_id':m.RELEASE,'execution_authorized':True,'authority_sha256':'e'*64,
            'source_hashes':a['source_hashes'],'output_path':'/private/output','fit_count':1,'retry':False}


class Contract(unittest.TestCase):
    def setUp(self):
        guard=patch('socket.socket',side_effect=AssertionError('network forbidden'))
        guard.start();self.addCleanup(guard.stop)

    def test_closed_source_data_runtime_and_scope(self):
        m.validate_authority(authority())
        changes=[lambda a:a.update(extra=True),lambda a:a['event'].update(Date='2025-12-08'),
          lambda a:a['inputs']['prepared_history'].update(sha256='0'*64),
          lambda a:a['inputs']['elevation'].update(bytes=True),
          lambda a:a.update(ordered_field_sha256=None),
          lambda a:a['packages'].update(mgcv='other'),lambda a:a.update(r_version='other'),
          lambda a:a['source_hashes'].pop('paired_rank_geometry.py')]
        for change in changes:
            a=authority();change(a)
            with self.assertRaises(ValueError):m.validate_authority(a)

    def test_external_release_cannot_reuse_authority_as_execution(self):
        a=authority();r=release(a);m.validate_release(r,'e'*64,a['source_hashes'])
        for key,value in [('execution_authorized',False),('fit_count',True),('retry',True),('authority_sha256','f'*64)]:
            bad=copy.deepcopy(r);bad[key]=value
            with self.assertRaises(ValueError):m.validate_release(bad,'e'*64,a['source_hashes'])

    def test_one_fd_hash_permissions_and_symlink_guards(self):
        with tempfile.TemporaryDirectory() as folder:
            p=Path(folder)/'input';p.write_bytes(b'synthetic');p.chmod(0o600)
            self.assertEqual(m.file_bytes(p,m.sha(b'synthetic'),private=True),b'synthetic')
            with self.assertRaises(ValueError):m.file_bytes(p,'0'*64)
            with self.assertRaises(ValueError):m.file_bytes(p,m.sha(b'synthetic'),limit=2)
            p.chmod(0o644)
            with self.assertRaises(ValueError):m.file_bytes(p,m.sha(b'synthetic'),private=True)
            link=Path(folder)/'link';link.symlink_to(p)
            with self.assertRaises(OSError):m.file_bytes(link,m.sha(b'synthetic'))

    def test_append_only_receipts_and_linked_outputs_reject(self):
        with tempfile.TemporaryDirectory() as folder:
            p=Path(folder)/'receipt';m.write_new(p,{'synthetic':True})
            self.assertEqual(p.stat().st_mode&0o777,0o600)
            with self.assertRaises(FileExistsError):m.write_new(p,{'retry':True})
            (Path(folder)/'link').symlink_to(p)
            with self.assertRaises(ValueError):m.tree_bytes(Path(folder))

    def test_exact_order_labels_not_a_startlist_or_model_input(self):
        rows=[{'athlete_id':str(i),'place':i,'status':'recorded_classified'} for i in range(1,112)]
        digest=m.sha(m.canonical([x['athlete_id'] for x in rows]))
        self.assertEqual(len(m.validate_labels(rows,digest)),111)
        for change in [lambda v:v.reverse(),lambda v:v[0].update(place=True),
                       lambda v:v[0].update(status='DNS'),lambda v:v[1].update(place=1)]:
            bad=copy.deepcopy(rows);change(bad)
            with self.assertRaises(ValueError):m.validate_labels(bad,digest)

    def test_cache_temporal_metadata_and_no_rebuild_path(self):
        head='ID,Date,Distance,Technique,MS,points,Place,prev_points_weighted,Period,AltitudeCategory\n'
        raw=(head+''.join('synthetic,2025-12-06,10,'+('F' if i<4847 else 'C')+',0,0,100,0,1,0\n' for i in range(24015))).encode()
        m.validate_cache(raw)
        with self.assertRaises(ValueError):m.validate_cache(raw.replace(b'2025-12-06',b'2025-12-07',1))
        with self.assertRaises(ValueError):m.validate_cache(raw.replace(b'points,',b'Elo,',1))
        self.assertFalse(hasattr(m,'prepare'))

    def test_column_major_normal_reconstruction_is_exact_and_finite(self):
        source=[{'simulation_sd':5,'mean_points':20},{'simulation_sd':10,'mean_points':40}]
        m.verify_latent_reconstruction([1,2,3,4],source,[[25,35],[60,80]])
        for values in [[1,3,2,4],[True,2,3,4],[1,float('nan'),3,4]]:
            with self.assertRaises(ValueError):m.verify_latent_reconstruction(values,source,[[25,35],[60,80]])

    def test_heldout_labels_absent_R_request_source_boundary(self):
        source=Path(m.__file__).read_text()
        request=source.split('    request={',1)[1].split('    write_new(runtime/',1)[0]
        self.assertNotIn("'labels'",request);self.assertNotIn("'place'",request)
        self.assertIn("'athlete_ids':ids",request)

    def test_unreleased_direct_worker_rejects_before_body_or_R(self):
        a=authority();r=release(a)
        with patch.object(m,'file_bytes',side_effect=[m.canonical(a),m.canonical(r)]), \
             patch('subprocess.run',side_effect=AssertionError('must not run R')), \
             patch('os.getpgrp',return_value=1),patch('os.getpid',return_value=2):
            with self.assertRaises(ValueError):m._worker('/authority','e'*64,'/release','f'*64,'/private/output')


class Resource(unittest.TestCase):
    def test_supervisor_success_and_wall_kill(self):
        with tempfile.TemporaryDirectory() as folder:
            root=Path(folder)
            with (root/'log').open('wb') as log:
                result=m.guarded([sys.executable,'-c','print("synthetic child")'],log,root,{'PATH':os.defpath},wall=2)
            self.assertEqual(result['returncode'],0);self.assertIsNone(result['termination_reason'])
            with (root/'log2').open('wb') as log:
                result=m.guarded([sys.executable,'-c','import time;time.sleep(3)'],log,root,{'PATH':os.defpath},wall=.08)
            self.assertEqual(result['termination_reason'],'wall_timeout');self.assertNotEqual(result['returncode'],0)

    def test_supervisor_monitored_memory_kill(self):
        with tempfile.TemporaryDirectory() as folder:
            root=Path(folder)
            with (root/'log').open('wb') as log:
                result=m.guarded([sys.executable,'-c','import time;x=bytearray(32*1024**2);time.sleep(3)'],log,root,{'PATH':os.defpath},wall=2,rss=8*1024**2)
            self.assertEqual(result['termination_reason'],'monitored_tree_rss_limit');self.assertNotEqual(result['returncode'],0)

    def test_descendant_memory_is_counted_and_group_is_terminated(self):
        with tempfile.TemporaryDirectory() as folder:
            root=Path(folder)
            grandchild='import time;x=bytearray(32*1024**2);time.sleep(3)'
            parent='import subprocess,sys,time;p=subprocess.Popen([sys.executable,"-c",'+repr(grandchild)+']);time.sleep(3)'
            with (root/'log').open('wb') as log:
                result=m.guarded([sys.executable,'-c',parent],log,root,{'PATH':os.defpath},wall=2,rss=45*1024**2)
            self.assertEqual(result['termination_reason'],'monitored_tree_rss_limit')
            self.assertNotEqual(result['returncode'],0)

    def test_output_size_kill(self):
        with tempfile.TemporaryDirectory() as folder:
            root=Path(folder)
            command=[sys.executable,'-c','import pathlib,time;pathlib.Path('+repr(str(root/'huge'))+').write_bytes(b"x"*2048);time.sleep(3)']
            with (root/'log').open('wb') as log:result=m.guarded(command,log,root,{'PATH':os.defpath},wall=2,output_limit=1024)
            self.assertEqual(result['termination_reason'],'private_output_limit')


class Scoring(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ids=[str(i) for i in range(1,112)]
        x=[[111-i]*1000 for i in range(111)];u=[[.5]*1000 for _ in ids]
        r=paired_rank_geometry(athlete_ids=ids,latent_scores=x,tie_priorities=u,clip_lower=0,clip_upper=100,position_thresholds=[1,3,5,10,30])
        cls.g={'athlete_ids':ids,'latent_scores':x,'tie_priorities':u,'position_thresholds':[1,3,5,10,30]}
        for name,arm in [('A0',r.clipped),('B1',r.latent)]:
            cls.g[name+'_ranks']=[list(row) for row in arm.ranks];cls.g[name+'_counts']=[list(row) for row in arm.counts]
            cls.g[name+'_probabilities']=[list(row) for row in arm.probabilities]
        cls.labels=[{'athlete_id':str(i),'place':i,'status':'recorded_classified'} for i in range(1,112)]

    def test_counts_full_field_and_exact_zero_loss(self):
        result=m.score_geometry(self.g,self.labels)
        for arm in result.values():
            self.assertEqual(arm['win_brier'],0);self.assertEqual(arm['podium_brier'],0)
            self.assertEqual(arm['winner_categorical_log_loss']['value'],0)

    def test_zero_winner_probability_is_infinite_not_epsilon(self):
        labels=copy.deepcopy(self.labels);labels[0]['place'],labels[-1]['place']=111,1
        result=m.score_geometry(self.g,labels)
        self.assertTrue(result['A0']['winner_categorical_log_loss']['infinite'])
        self.assertIsNone(result['A0']['winner_categorical_log_loss']['value'])

    def test_mutated_counts_order_and_bool_reject(self):
        for change in [lambda g:g['A0_counts'][0].__setitem__(0,999),
                       lambda g:g['A0_ranks'][0].__setitem__(0,True),
                       lambda g:g['athlete_ids'].reverse(),
                       lambda g:g['A0_probabilities'][0].__setitem__(0,.4)]:
            g=copy.deepcopy(self.g);change(g)
            with self.assertRaises(ValueError):m.score_geometry(g,self.labels)

if __name__=='__main__':unittest.main()
