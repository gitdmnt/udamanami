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
            {'jsonrpc': '2.0', 'id': 3, 'method': 'tools/call', 'params': {'name': 'prompt', 'arguments': {'action': 'save', 'name': 'p', 'purpose': 'test', 'positive': 'cat', 'negative': '', 'settings': {}}}},
            {'jsonrpc': '2.0', 'id': 4, 'method': 'tools/call', 'params': {'name': 'prompt', 'arguments': {'action': 'list'}}},
        ]
        result = subprocess.run([sys.executable, str(SCRIPT), str(Path(self.tmp.name) / 'work')], input=''.join(json.dumps(m) + '\n' for m in messages), text=True, capture_output=True, check=True)
        replies = [json.loads(line) for line in result.stdout.splitlines()]
        self.assertEqual(replies[0]['result']['protocolVersion'], '2025-03-26')
        tools = {tool['name']: tool for tool in replies[1]['result']['tools']}
        self.assertEqual(set(tools), {'generate_image', 'get_image', 'get_comfyui_info', 'run_workflow', 'workflow', 'prompt'})
        for name in ('workflow', 'prompt'):
            self.assertEqual(tools[name]['inputSchema']['required'], ['action'])
        self.assertEqual(json.loads(replies[3]['result']['content'][0]['text'])['p']['positive'], 'cat')

    def test_crud_and_run(self):
        m = self.m
        def call(tool, action, **args):
            result = m.handle({'method': 'tools/call', 'params': {'name': tool, 'arguments': {'action': action, **args}}})
            if result.get('isError'):
                raise ValueError(result['content'][0]['text'])
            text = result['content'][0]['text']
            return json.loads(text) if action == 'list' else text

        with patch.object(m, 'request', return_value=json.dumps(INFO).encode()):
            call('workflow', 'save', name='w', workflow=json.dumps(GRAPH))
            with self.assertRaises(ValueError):
                call('workflow', 'save', name='w', workflow=GRAPH)
            with self.assertRaises(ValueError):
                call('workflow', 'update', name='w', workflow={'1': {'class_type': 'bad', 'inputs': {}}})
            self.assertEqual(call('workflow', 'list')['w'], GRAPH)
            call('workflow', 'update', name='w', workflow=GRAPH)
        call('prompt', 'save', name='p', purpose='test', positive='cat', negative='', settings={'seed': 1})
        call('prompt', 'update', name='p', positive='dog')
        with patch.object(m, 'request', side_effect=[json.dumps(INFO).encode(), b'{"prompt_id":"abc"}']) as req:
            self.assertEqual(m.run({'name': 'w', 'prompt_name': 'p', 'parameters': {'seed': 42}}), 'abc')
            inputs = req.call_args.args[1]['prompt']['4']['inputs']
            self.assertEqual(inputs['text'], 'dog')
            self.assertEqual(inputs['seed'], 42)
        with self.assertRaises(ValueError):
            m.expand('{{missing}}', {})
        self.assertEqual(m.expand('x {{seed}}', {'seed': 2}), 'x 2')
        for kind, name in [('workflow', 'w'), ('prompt', 'p')]:
            call(kind, 'delete', name=name)
            self.assertEqual(call(kind, 'list'), {})
            with self.assertRaises(ValueError):
                call(kind, 'delete', name=name)
            for action in ('save', 'update', 'delete', 'invalid'):
                with self.assertRaises(ValueError):
                    call(kind, action)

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
