import importlib.util
import io
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

SCRIPT = Path(__file__).with_name('comfyui_mcp.py')


class ComfyTest(unittest.TestCase):
    def test_stdio(self):
        messages = [
            {'jsonrpc': '2.0', 'id': 1, 'method': 'initialize', 'params': {'protocolVersion': '2025-03-26'}},
            {'jsonrpc': '2.0', 'method': 'notifications/initialized'},
            {'jsonrpc': '2.0', 'id': 2, 'method': 'tools/list'},
        ]
        result = subprocess.run([sys.executable, str(SCRIPT), '/tmp/work'], input=''.join(json.dumps(m) + '\n' for m in messages), text=True, capture_output=True, check=True)
        replies = [json.loads(line) for line in result.stdout.splitlines()]
        self.assertEqual(replies[0]['result']['protocolVersion'], '2025-03-26')
        self.assertEqual([t['name'] for t in replies[1]['result']['tools']], ['generate_image', 'get_image'])

    def test_submission_pending_and_download(self):
        with tempfile.TemporaryDirectory() as tmp, patch.object(sys, 'argv', ['server', tmp]), patch.object(sys, 'stdin', io.StringIO()):
            spec = importlib.util.spec_from_file_location('comfy', SCRIPT)
            module = importlib.util.module_from_spec(spec)
            spec.loader.exec_module(module)
            with patch.object(module, 'request', return_value=b'{"prompt_id":"abc"}') as req:
                self.assertEqual(module.generate({'prompt': 'cat', 'seed': 42}), 'abc')
                self.assertEqual(req.call_args.args[1]['prompt']['7']['inputs']['seed'], 42)
            with patch.object(module, 'request', return_value=b'{}'):
                self.assertEqual(module.get_image({'prompt_id': 'abc'}), 'pending')
            history = {'abc': {'outputs': {'9': {'images': [{'filename': 'test.png', 'subfolder': '', 'type': 'output'}]}}}}
            with patch.object(module, 'request', side_effect=[json.dumps(history).encode(), b'png']):
                name = module.get_image({'prompt_id': 'abc'})
                self.assertEqual((Path(tmp) / name).read_bytes(), b'png')
                self.assertEqual(Path(name).name, name)


if __name__ == '__main__':
    unittest.main()
