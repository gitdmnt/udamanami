import fcntl
import json
import os
import re
import secrets
import sys
import tempfile
import urllib.parse
import urllib.request
from pathlib import Path

BASE = 'http://127.0.0.1:8000'
WORK = Path(sys.argv[1])
DATA = WORK.parent / 'comfyui-data'
PLACEHOLDER = re.compile(r'{{\s*([a-zA-Z_][a-zA-Z0-9_]*)\s*}}')


def request(path, data=None):
    body = None if data is None else json.dumps(data).encode()
    req = urllib.request.Request(BASE + path, data=body, headers={'Content-Type': 'application/json'})
    with urllib.request.urlopen(req, timeout=10) as response:
        return response.read()


def graph_value(value):
    if isinstance(value, str):
        value = json.loads(value)
    if not isinstance(value, dict) or not value:
        raise ValueError('workflow must be a non-empty API-format JSON object')
    return value


def validate(graph):
    info = json.loads(request('/object_info'))
    for node_id, node in graph.items():
        if not isinstance(node, dict) or node.get('class_type') not in info:
            raise ValueError(f'node {node_id}: unknown class_type')
        inputs = node.get('inputs')
        if not isinstance(inputs, dict):
            raise ValueError(f'node {node_id}: inputs must be an object')
        spec = info[node['class_type']].get('input', {})
        required = spec.get('required', {})
        allowed = {**required, **spec.get('optional', {})}
        missing = required.keys() - inputs.keys()
        if missing:
            raise ValueError(f'node {node_id}: missing inputs: {sorted(missing)}')
        for key, value in inputs.items():
            if key not in allowed:
                raise ValueError(f'node {node_id}: unknown input {key}')
            if isinstance(value, list) and len(value) == 2 and isinstance(value[0], str) and isinstance(value[1], int):
                if value[0] not in graph or value[1] < 0:
                    raise ValueError(f'node {node_id}: invalid link {key}')
                continue
            if isinstance(value, str) and PLACEHOLDER.search(value):
                continue
            kind = allowed[key][0]
            if isinstance(kind, list) and value not in kind:
                raise ValueError(f'node {node_id}: invalid value for {key}')
            types = {'STRING': str, 'INT': int, 'FLOAT': (int, float), 'BOOLEAN': bool}
            if isinstance(kind, str) and kind in types and (not isinstance(value, types[kind]) or (isinstance(value, bool) and kind in ('INT', 'FLOAT'))):
                raise ValueError(f'node {node_id}: invalid type for {key}')
    return graph


def generate(args):
    graph = graph_value(args['workflow'])
    return json.loads(request('/prompt', {'prompt': graph}))['prompt_id']


def get_image(args):
    prompt_id = args['prompt_id']
    history = json.loads(request('/history/' + urllib.parse.quote(prompt_id, safe='')))
    if prompt_id not in history:
        return 'pending'
    entry = history[prompt_id]
    if entry.get('status', {}).get('status_str') == 'error':
        raise RuntimeError('ComfyUI generation failed: ' + json.dumps(entry['status'], ensure_ascii=False))
    images = [image for output in entry.get('outputs', {}).values() for image in output.get('images', [])]
    if not images:
        raise RuntimeError('ComfyUI returned no image')
    image = images[0]
    query = urllib.parse.urlencode({k: image[k] for k in ('filename', 'subfolder', 'type')})
    data = request('/view?' + query)
    WORK.mkdir(parents=True, exist_ok=True)
    name = 'comfyui-' + secrets.token_hex(16) + '.png'
    with (WORK / name).open('xb') as f:
        f.write(data)
    return name


def info(args):
    node = args.get('node')
    path = '/object_info' + ('/' + urllib.parse.quote(node, safe='') if node else '')
    return json.loads(request(path))


def store(kind, action, args):
    DATA.mkdir(parents=True, exist_ok=True)
    path = DATA / (kind + '.json')
    with (DATA / (kind + '.lock')).open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        records = json.loads(path.read_text()) if path.exists() else {}
        if action == 'list':
            return records
        name = args['name']
        if not isinstance(name, str) or not name.strip():
            raise ValueError('name must not be empty')
        if action == 'save' and name in records:
            raise ValueError('name already exists')
        if action in ('update', 'delete') and name not in records:
            raise ValueError('name not found')
        if action == 'delete':
            del records[name]
        elif kind == 'workflows':
            records[name] = validate(graph_value(args['workflow']))
        else:
            previous = records.get(name, {})
            record = {key: args.get(key, previous.get(key)) for key in ('purpose', 'positive', 'negative', 'settings')}
            if any(record[key] is None for key in record):
                raise ValueError('purpose, positive, negative and settings are required')
            if any(not isinstance(record[key], str) for key in ('purpose', 'positive', 'negative')) or not isinstance(record['settings'], dict):
                raise ValueError('purpose, positive and negative must be strings; settings must be an object')
            records[name] = record
        fd, tmp = tempfile.mkstemp(dir=DATA, prefix='.tmp-')
        try:
            with os.fdopen(fd, 'w') as f:
                json.dump(records, f, ensure_ascii=False, indent=2)
            os.replace(tmp, path)
        finally:
            if os.path.exists(tmp):
                os.unlink(tmp)
        return 'ok'


def manage(kind, args):
    action = args.get('action')
    if kind == 'workflows' and action == 'run':
        if 'name' not in args:
            raise ValueError('missing required parameters: name')
        return run(args)
    if action not in ('save', 'list', 'update', 'delete'):
        raise ValueError('action must be save, list, update, delete' + (' or run' if kind == 'workflows' else '') + '')
    required = [] if action == 'list' else ['name']
    if kind == 'workflows' and action in ('save', 'update'):
        required.append('workflow')
    if kind == 'prompts' and action == 'save':
        required.extend(('purpose', 'positive', 'negative', 'settings'))
    missing = [key for key in required if key not in args]
    if missing:
        raise ValueError('missing required parameters: ' + ', '.join(missing))
    return store(kind, action, args)


def expand(value, params):
    if isinstance(value, dict):
        return {k: expand(v, params) for k, v in value.items()}
    if isinstance(value, list):
        return [expand(v, params) for v in value]
    if not isinstance(value, str):
        return value
    def lookup(match):
        key = match.group(1)
        if key not in params:
            raise ValueError(f'missing parameter: {key}')
        return params[key]
    match = PLACEHOLDER.fullmatch(value)
    if match:
        return lookup(match)
    return PLACEHOLDER.sub(lambda m: str(lookup(m)), value)


def run(args):
    workflows = store('workflows', 'list', {})
    if args['name'] not in workflows:
        raise ValueError('workflow not found')
    params = {}
    if args.get('prompt_name'):
        prompts = store('prompts', 'list', {})
        if args['prompt_name'] not in prompts:
            raise ValueError('prompt not found')
        prompt = prompts[args['prompt_name']]
        params.update(prompt['settings'])
        params.update(positive=prompt['positive'], negative=prompt['negative'])
    params.update(args.get('parameters', {}))
    graph = expand(workflows[args['name']], params)
    validate(graph)
    return generate({'workflow': graph})


def schema(properties, required=()):
    return {'type': 'object', 'properties': properties, 'required': list(required)}


S = {'type': 'string'}
O = {'type': 'object'}
GRAPH = {'oneOf': [O, S], 'description': 'ComfyUI API format graph as an object or JSON string'}
TOOLS = [
    ('get_image', 'Return pending or the first image path relative to work.', schema({'prompt_id': S}, ['prompt_id']), get_image),
    ('get_comfyui_info', 'Get object_info, including node definitions and model choices; optionally filter by node class.', schema({'node': S}), info),
    ('workflow', 'Manage workflows: list needs only action; run requires name, expands placeholders and submits the saved workflow to ComfyUI, returning prompt_id (optional prompt_name and parameters; parameters override saved prompt values and settings); save and update require name and workflow; delete requires name. Save and update validate against object_info.', schema({'action': {'type': 'string', 'enum': ['save', 'list', 'update', 'delete', 'run']}, 'name': S, 'workflow': GRAPH, 'prompt_name': S, 'parameters': O}, ['action']), lambda a: manage('workflows', a)),
    ('prompt', 'Manage prompts: list needs only action; save requires name, purpose, positive, negative and settings; update requires name and changes supplied fields; delete requires name.', schema({'action': {'type': 'string', 'enum': ['save', 'list', 'update', 'delete']}, 'name': S, 'purpose': S, 'positive': S, 'negative': S, 'settings': O}, ['action']), lambda a: manage('prompts', a)),
]


def handle(message):
    method = message.get('method')
    if method == 'initialize':
        return {'protocolVersion': message['params']['protocolVersion'], 'capabilities': {'tools': {}}, 'serverInfo': {'name': 'comfyui', 'version': '2.0'}}
    if method == 'tools/list':
        return {'tools': [{'name': n, 'description': d, 'inputSchema': s} for n, d, s, _ in TOOLS]}
    if method == 'tools/call':
        try:
            params = message['params']
            func = next((f for n, _, _, f in TOOLS if n == params['name']), None)
            if func is None:
                raise ValueError('unknown tool')
            result = func(params.get('arguments', {}))
            text = result if isinstance(result, str) else json.dumps(result, ensure_ascii=False)
            return {'content': [{'type': 'text', 'text': text}]}
        except Exception as exc:
            return {'content': [{'type': 'text', 'text': str(exc)}], 'isError': True}
    raise ValueError('unknown method')


def main():
    for line in sys.stdin:
        try:
            message = json.loads(line)
            if 'id' not in message:
                continue
            try:
                response = {'jsonrpc': '2.0', 'id': message['id'], 'result': handle(message)}
            except Exception as exc:
                response = {'jsonrpc': '2.0', 'id': message['id'], 'error': {'code': -32603, 'message': str(exc)}}
            print(json.dumps(response, ensure_ascii=False), flush=True)
        except (ValueError, TypeError):
            print(json.dumps({'jsonrpc': '2.0', 'id': None, 'error': {'code': -32700, 'message': 'Parse error'}}), flush=True)


if __name__ == '__main__':
    main()
