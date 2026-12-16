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
    ('list_voices', 'List the OpenVoiSona voices: id, name, styles (the order style_weights uses) and default_style_weights.', {'type': 'object', 'properties': {}, 'required': []}, list_voices),
    ('synthesize', 'Synthesize text with a voice and save the WAV in work; returns its path relative to work. Defaults (Normal style only, speed 1, intonation 1) sound flat: on every call set style_weights, intonation and speed, and pitch when it helps, to match the emotion and situation of the line. Pick the voice that suits the scene and switch voice_id freely between calls.', {
        'type': 'object',
        'properties': {
            'voice_id': {**S, 'description': 'Voice id from list_voices; choose per line or scene, and switch voices freely (e.g. per speaker)'},
            'text': S,
            'speed': {**N, 'description': 'Speaking-rate multiplier, 0.2 to 5.0; 1.0 = normal. Match the tempo of the line: about 1.1 to 1.25 for excited, hurried or angry, 0.85 to 0.95 for sad, soothing or thoughtful'},
            'pitch': {**N, 'description': 'Pitch shift in cents, -600 to 600. Raise (about +30 to +80) for bright lines, lower (about -30 to -80) for calm, serious or gloomy ones; +30 to +100 with a negative alpha_shift makes a younger voice'},
            'intonation': {**N, 'description': 'Intonation scale, 0 to 2; 0 = monotone, 1 = normal. Raise to about 1.15 to 1.4 for emotional lines; 1 or below sounds flat'},
            'volume': {**N, 'description': 'Volume in dB, -8 to 8. Lower for whispers, raise for shouts'},
            'alpha_shift': {**N, 'description': 'Formant shift, -1 to 1; negative sounds younger, positive more mature. About -0.1 to -0.25 for a childlike voice'},
            'husky': {**N, 'description': 'Huskiness, -20 to 20. Add a little for whispers, tiredness or near tears'},
            'style_weights': {'type': 'array', 'items': N, 'description': 'One weight >= 0 per style, in the order list_voices gives; normalized to sum 1. Set it on every call to the emotion of the line, mixing Normal with an emotion style (e.g. [0.3, 0.7, 0, 0, 0] for happy)'},
            'readings': {'type': 'array', 'items': READING, 'description': 'Readings for spans of text: start and end are code point offsets (end excluded), pronunciation in katakana, optional accent nucleus mora (0 = flat). Use it to fix misread words and unnatural accents'},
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
