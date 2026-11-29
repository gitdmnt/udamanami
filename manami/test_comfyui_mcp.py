import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

SCRIPT = Path(__file__).with_name('comfyui_mcp.py')
INFO = {'Test': {'input': {'required': {'text': ['STRING'], 'seed': ['INT'], 'model': [['a', 'b']]}}}}
GRAPH = {'4': {'class_type': 'Test', 'inputs': {'text': '{{positive}}', 'seed': '{{seed}}', 'model': 'a'}}}


class ComfyTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        with patch.object(sys, 'argv', ['server', str(Path(self.tmp.name) / 'work')]):
            spec = importlib.util.spec_from_file_location('comfy', SCRIPT)
            self.m = importlib.util.module_from_spec(spec)
            spec.loader.exec_module(self.m)

    def test_stdio(self):
        messages = [
            {'jsonrpc': '2.0', 'id': 1, 'method': 'initialize', 'params': {'protocolVersion': '2025-03-26'}},
            {'jsonrpc': '2.0', 'method': 'notifications/initialized'},
            {'jsonrpc': '2.0', 'id': 2, 'method': 'tools/list'},
            {'jsonrpc': '2.0', 'id': 3, 'method': 'tools/call', 'params': {'name': 'save_prompt', 'arguments': {'name': 'p', 'purpose': 'test', 'positive': 'cat', 'negative': '', 'settings': {}}}},
            {'jsonrpc': '2.0', 'id': 4, 'method': 'tools/call', 'params': {'name': 'list_prompts', 'arguments': {}}},
        ]
        result = subprocess.run([sys.executable, str(SCRIPT), str(Path(self.tmp.name) / 'work')], input=''.join(json.dumps(m) + '\n' for m in messages), text=True, capture_output=True, check=True)
        replies = [json.loads(line) for line in result.stdout.splitlines()]
        self.assertEqual(replies[0]['result']['protocolVersion'], '2025-03-26')
        self.assertEqual(len(replies[1]['result']['tools']), 12)
        self.assertEqual(json.loads(replies[3]['result']['content'][0]['text'])['p']['positive'], 'cat')

    def test_crud_and_run(self):
        m = self.m
        with patch.object(m, 'request', return_value=json.dumps(INFO).encode()):
            m.store('workflows', 'save', {'name': 'w', 'workflow': json.dumps(GRAPH)})
            with self.assertRaises(ValueError):
                m.store('workflows', 'save', {'name': 'w', 'workflow': GRAPH})
            with self.assertRaises(ValueError):
                m.store('workflows', 'update', {'name': 'w', 'workflow': {'1': {'class_type': 'bad', 'inputs': {}}}})
            self.assertEqual(m.store('workflows', 'list', {})['w'], GRAPH)
            m.store('workflows', 'update', {'name': 'w', 'workflow': GRAPH})
        m.store('prompts', 'save', {'name': 'p', 'purpose': 'test', 'positive': 'cat', 'negative': '', 'settings': {'seed': 1}})
        m.store('prompts', 'update', {'name': 'p', 'positive': 'dog'})
        with patch.object(m, 'request', side_effect=[json.dumps(INFO).encode(), b'{"prompt_id":"abc"}']) as req:
            self.assertEqual(m.run({'name': 'w', 'prompt_name': 'p', 'parameters': {'seed': 42}}), 'abc')
            inputs = req.call_args.args[1]['prompt']['4']['inputs']
            self.assertEqual(inputs['text'], 'dog')
            self.assertEqual(inputs['seed'], 42)
        with self.assertRaises(ValueError):
            m.expand('{{missing}}', {})
        self.assertEqual(m.expand('x {{seed}}', {'seed': 2}), 'x 2')
        for kind, name in [('workflows', 'w'), ('prompts', 'p')]:
            m.store(kind, 'delete', {'name': name})
            self.assertEqual(m.store(kind, 'list', {}), {})
            with self.assertRaises(ValueError):
                m.store(kind, 'delete', {'name': name})

    def test_validation(self):
        m = self.m
        with patch.object(m, 'request', return_value=json.dumps(INFO).encode()):
            for inputs in ({'text': 'x', 'seed': 1}, {'text': 'x', 'seed': True, 'model': 'a'}, {'text': 'x', 'seed': 1, 'model': 'missing'}):
                with self.assertRaises(ValueError):
                    m.validate({'1': {'class_type': 'Test', 'inputs': inputs}})

    def test_submission_pending_and_download(self):
        m = self.m
        with patch.object(m, 'request', return_value=b'{"prompt_id":"abc"}') as req:
            self.assertEqual(m.generate({'workflow': GRAPH}), 'abc')
            self.assertEqual(req.call_args.args[1]['prompt'], GRAPH)
        with patch.object(m, 'request', return_value=b'{}'):
            self.assertEqual(m.get_image({'prompt_id': 'abc'}), 'pending')
        history = {'abc': {'outputs': {'17': {'images': [{'filename': 'test.png', 'subfolder': '', 'type': 'output'}]}}}}
        with patch.object(m, 'request', side_effect=[json.dumps(history).encode(), b'png']):
            name = m.get_image({'prompt_id': 'abc'})
            self.assertEqual((m.WORK / name).read_bytes(), b'png')
            self.assertEqual(Path(name).name, name)


if __name__ == '__main__':
    unittest.main()
