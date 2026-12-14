"""Match the review to the Gallery export and download unmodified images for private local review."""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
from pathlib import Path
import re
from urllib.request import urlopen


def download(job):
    dest, key = job
    if not dest.exists():
        for url in [f'https://lh3.googleusercontent.com/d/{key}=w1500',
                    f'https://drive.google.com/thumbnail?id={key}&sz=w1500']:
            try:
                with urlopen(url, timeout=25) as response:
                    image = response.read(5000000)
                if image.startswith(b'\xff\xd8') and image.endswith(b'\xff\xd9'):
                    dest.touch(mode=0o600)
                    dest.write_bytes(image)
                    break
            except OSError:
                continue
        else:
            return dest.name


def build(private, gallery, boxes):
    rows = json.loads((private / 'candidates.json').read_text())
    ids = {r['cam'] for r in rows}
    directory = private / 'photos'
    directory.mkdir(mode=0o700, exist_ok=True)
    found = [r for r in json.loads(gallery.read_text()) if r['CAM_ID'] in ids]
    if len(found) != len(ids) or {r['CAM_ID'] for r in found} != ids:
        raise ValueError('Each CAM must match one Gallery record')
    regions = json.loads(boxes.read_text())
    jobs, views = {}, {}
    for entry in found:
        cam = entry['CAM_ID']
        views[cam] = {}
        for side in 'dv':
            url = entry['URL' + side]
            match = re.fullmatch(r'https://drive\.google\.com/uc\?id=([\w-]+)', url)
            names = [p['Name'] for p in entry['all_photos'] if p['URL_to_view'] == url]
            if not match or len(names) != 1 or not re.fullmatch(r'CAM\d{6}', cam) or not re.fullmatch(cam + '_?' + side + r'\.jpg', names[0], re.I):
                raise ValueError(f'Cannot verify photo name for {cam}{side}')
            key = match[1]
            if key in jobs.values():
                raise ValueError('Repeated image')
            jobs[directory / f'{cam}{side}.jpg'] = key
            region = next((r['box'] for r in regions.get(cam + side, []) if r.get('file') == key), None)
            if region:
                # Give the wing edges a margin. Open the full image to see the label and scale.
                region = [round(x + pad, 4) for x, pad in zip(region, (-.035, -.035, .035, .035))]
            views[cam][side] = region
    with ThreadPoolExecutor(max_workers=4) as pool:
        failed = list(filter(None, pool.map(download, jobs.items())))
    if failed:
        raise ValueError(f'Could not retrieve {failed}')
    for row in rows:
        row['views'] = views[row['cam']]
    tmp = private / 'candidates.tmp'
    tmp.touch(mode=0o600)
    tmp.write_text(json.dumps(rows, ensure_ascii=False) + '\n')
    tmp.replace(private / 'candidates.json')
    print(len(views), 'specimens', len(jobs), 'photos')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ['private', 'gallery', 'boxes']:
        parser.add_argument(name, type=Path)
    build(**vars(parser.parse_args()))
