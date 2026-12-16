import json
import os
import secrets
import sys
import urllib.error
import urllib.request
from pathlib import Path

BASE = os.environ.get('OPENVOISONA_URL', 'http://127.0.0.1:8080').rstrip('/')
WORK = Path(sys.argv[1])
PARAMS = ('speed', 'pitch', 'intonation', 'volume', 'alpha_shift', 'husky', 'style_weights')


def request(path, data=None):
    body = None if data is None else json.dumps(data).encode()
    req = urllib.request.Request(BASE + path, data=body, headers={'Content-Type': 'application/json'})
    try:
        with urllib.request.urlopen(req, timeout=120) as response:
            return response.read()
    except urllib.error.HTTPError as exc:
        raise RuntimeError(f'OpenVoiSona {exc.code}: {exc.read().decode(errors="replace")}') from exc


def list_voices(args):
    return json.loads(request('/api/voices'))


def synthesize(args):
    missing = [key for key in ('voice_id', 'text') if not args.get(key)]
    if missing:
        raise ValueError('missing required parameters: ' + ', '.join(missing))
    body = {'voice_id': args['voice_id'], 'text': args['text'], 'params': {k: args[k] for k in PARAMS if k in args}}
    if 'readings' in args:
        body['readings'] = args['readings']
    data = request('/api/synthesize', body)
    WORK.mkdir(parents=True, exist_ok=True)
    name = 'voisona-' + secrets.token_hex(16) + '.wav'
    with (WORK / name).open('xb') as f:
        f.write(data)
    return name


N = {'type': 'number'}
S = {'type': 'string'}
READING = {'type': 'object', 'properties': {'start': {'type': 'integer'}, 'end': {'type': 'integer'}, 'pronunciation': S, 'accent': {'type': 'integer'}}, 'required': ['start', 'end', 'pronunciation']}
TOOLS = [
    ('list_voices', 'List the OpenVoiSona voices: id, name, styles and default_style_weights.', {'type': 'object', 'properties': {}, 'required': []}, list_voices),
    ('synthesize', 'Synthesize text with a voice and save the WAV in work; returns its path relative to work.', {
        'type': 'object',
        'properties': {
            'voice_id': S,
            'text': S,
            'speed': {**N, 'description': 'Speaking-rate multiplier, 0.2 to 5.0; 1.0 = normal'},
            'pitch': {**N, 'description': 'Pitch shift in cents, -600 to 600'},
            'intonation': {**N, 'description': 'Intonation scale, 0 to 2; 0 = monotone, 1 = normal'},
            'volume': {**N, 'description': 'Volume in dB, -8 to 8'},
            'alpha_shift': {**N, 'description': 'Formant shift, -1 to 1'},
            'husky': {**N, 'description': 'Huskiness, -20 to 20'},
            'style_weights': {'type': 'array', 'items': N, 'description': 'One weight >= 0 per style, in the order list_voices gives; normalized to sum 1'},
            'readings': {'type': 'array', 'items': READING, 'description': 'Readings for spans of text: start and end are code point offsets (end excluded), pronunciation in katakana, optional accent nucleus mora (0 = flat)'},
        },
        'required': ['voice_id', 'text'],
    }, synthesize),
]


def handle(message):
    method = message.get('method')
    if method == 'initialize':
        return {'protocolVersion': message['params']['protocolVersion'], 'capabilities': {'tools': {}}, 'serverInfo': {'name': 'voisona', 'version': '1.0'}}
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
