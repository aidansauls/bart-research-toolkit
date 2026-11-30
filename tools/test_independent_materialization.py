"""Verify shipped independent examples reproduce the generated source and profile semantics."""
import tempfile, json
from pathlib import Path
import yaml
from independent_demo import generate
ROOT=Path(__file__).resolve().parents[1]
def main():
    with tempfile.TemporaryDirectory() as tmp:
        for case in generate(Path(tmp)/'generated'):
            name=case['name']
            assert (ROOT/'example_data'/case['input'].name).read_bytes()==case['input'].read_bytes()
            directory=ROOT/'configs/examples'/name
            assert {f.name for f in directory.iterdir()}=={f.name for f in case['profile'].iterdir()}
            for f in case['profile'].glob('*.yml'):
                expected=json.loads(f.read_text())
                if f.stem=='experiment':expected['source']['path']='example_data/'+case['input'].name
                if f.stem=='processing':expected['output_directory']='outputs'
                if f.stem=='preflight':expected['allow_automatic']=False
                assert yaml.safe_load((directory/f.name).read_text())==expected,(name,f.name)
    print('INDEPENDENT MATERIALIZED EXAMPLES MATCH GENERATED PROFILES AND INPUTS')
if __name__=='__main__':main()
