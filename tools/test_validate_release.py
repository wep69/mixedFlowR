"""Synthetic Python fixtures only. Never exercises R or certifies scientific gates."""
import csv, pathlib, tempfile, unittest
from validate_release import check_status, manifest_errors, gate_rows, sha, MANIFEST
class TestRunner(unittest.TestCase):
    def test_check(self):
        with tempfile.TemporaryDirectory() as d:
            p=pathlib.Path(d)/'check.log'
            self.assertEqual(check_status(p),'missing')
            for line,expected in [('Status: OK','clean'),('Status: 1 NOTE','notes_review'),('Status: 1 WARNING, 1 NOTE','failure'),('Status: 1 ERROR','failure'),('unfinished','unverified')]:
                p.write_text(line+'\n'); self.assertEqual(check_status(p),expected)
    def test_gate_never_approved(self):
        g=[dict(gate='G12',title='simulation',steps='a;b',review='review')]
        for statuses,pilot,expected in [({},False,'pending_execution'),({'a':'failed'},False,'failed_or_blocked'),({'a':'completed','b':'completed'},True,'pilot_only'),({'a':'completed','b':'completed'},False,'review_required')]:
            self.assertEqual(gate_rows(g,statuses,pilot)[0]['status'],expected)
    def test_manifest_tamper(self):
        with tempfile.TemporaryDirectory() as d:
            p=pathlib.Path(d); f=p/'a'; f.write_bytes(b'x'); m=p/MANIFEST;m.parent.mkdir(parents=True)
            with m.open('w',newline='') as h:
                w=csv.writer(h); w.writerow(['path','bytes','sha256']);w.writerow(['a',1,sha(f)])
            self.assertEqual(manifest_errors(p),[])
            f.write_bytes(b'y');self.assertTrue(manifest_errors(p));f.write_bytes(b'x');(p/'extra').write_text('x');self.assertTrue(manifest_errors(p))
if __name__=='__main__': unittest.main()
