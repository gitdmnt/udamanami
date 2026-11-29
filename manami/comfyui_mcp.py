import json
import secrets
import sys
import urllib.parse
import urllib.request
from pathlib import Path

BASE = 'http://127.0.0.1:8000'
WORK = Path(sys.argv[1])


def request(path, data=None):
    body = None if data is None else json.dumps(data).encode()
    req = urllib.request.Request(BASE + path, data=body, headers={'Content-Type': 'application/json'})
    with urllib.request.urlopen(req, timeout=10) as response:
        return response.read()


def generate(args):
    prompt = args['prompt']
    seed = args.get('seed', secrets.randbits(50))
    graph = {
        '1': {'class_type': 'UNETLoader', 'inputs': {'unet_name': 'anima-turbo-v1.1.safetensors', 'weight_dtype': 'default'}},
        '2': {'class_type': 'CLIPLoader', 'inputs': {'clip_name': 'qwen_3_06b_base.safetensors', 'type': 'stable_diffusion', 'device': 'default'}},
        '3': {'class_type': 'VAELoader', 'inputs': {'vae_name': 'qwen_image_vae.safetensors'}},
        '4': {'class_type': 'CLIPTextEncode', 'inputs': {'text': prompt, 'clip': ['2', 0]}},
        '5': {'class_type': 'CLIPTextEncode', 'inputs': {'text': args.get('negative_prompt', 'low quality, blurry, bad anatomy'), 'clip': ['2', 0]}},
        '6': {'class_type': 'EmptyLatentImage', 'inputs': {'width': args.get('width', 1024), 'height': args.get('height', 1536), 'batch_size': 1}},
        '7': {'class_type': 'KSampler', 'inputs': {'seed': seed, 'steps': 12, 'cfg': 1, 'sampler_name': 'er_sde', 'scheduler': 'simple', 'denoise': 1.0, 'model': ['1', 0], 'positive': ['4', 0], 'negative': ['5', 0], 'latent_image': ['6', 0]}},
        '8': {'class_type': 'VAEDecode', 'inputs': {'samples': ['7', 0], 'vae': ['3', 0]}},
        '9': {'class_type': 'SaveImage', 'inputs': {'images': ['8', 0], 'filename_prefix': 'manami'}},
    }
    result = json.loads(request('/prompt', {'prompt': graph}))
    prompt_id = result['prompt_id']
    return prompt_id


def get_image(args):
    prompt_id = args['prompt_id']
    history = json.loads(request('/history/' + urllib.parse.quote(prompt_id, safe='')))
    if prompt_id not in history:
        return 'pending'
    entry = history[prompt_id]
    if entry.get('status', {}).get('status_str') == 'error':
        raise RuntimeError('ComfyUI generation failed: ' + json.dumps(entry['status'], ensure_ascii=False))
    images = entry.get('outputs', {}).get('9', {}).get('images', [])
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



def handle(message):
    method = message.get('method')
    if method == 'initialize':
        return {'protocolVersion': message['params']['protocolVersion'], 'capabilities': {'tools': {}}, 'serverInfo': {'name': 'comfyui', 'version': '1.0'}}
    if method == 'tools/list':
        return {'tools': [{'name': 'generate_image', 'description': 'Submit a non-explicit image to ComfyUI and return its prompt_id.', 'inputSchema': {'type': 'object', 'properties': {'prompt': {'type': 'string'}, 'negative_prompt': {'type': 'string'}, 'width': {'type': 'integer'}, 'height': {'type': 'integer'}, 'seed': {'type': 'integer'}}, 'required': ['prompt']}}, {'name': 'get_image', 'description': 'Check a generation by prompt_id. Returns pending or the image path relative to work.', 'inputSchema': {'type': 'object', 'properties': {'prompt_id': {'type': 'string'}}, 'required': ['prompt_id']}}]}
    if method == 'tools/call':
        try:
            params = message['params']
            if params['name'] == 'generate_image':
                result = generate(params['arguments'])
            elif params['name'] == 'get_image':
                result = get_image(params['arguments'])
            else:
                raise ValueError('unknown tool')
            return {'content': [{'type': 'text', 'text': result}]}
        except Exception as exc:
            return {'content': [{'type': 'text', 'text': str(exc)}], 'isError': True}
    raise ValueError('unknown method')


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
