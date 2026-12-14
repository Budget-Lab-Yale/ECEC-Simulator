"""Extract the pinned commit of tax-simulator-gpu and add the credits-off law.

    python src/tax_shells/pin_calculator.py <work_dir>

Writes <work_dir>/calculator/ with the commit's files, a PINNED_COMMIT stamp,
and the alternative-law folders `ecec_credits_off` (child care, child tax and
earned income credits zero) and `ecec_cdctc_off` (child care credit zero). The repository itself is only read.
"""

import hashlib
import subprocess
import sys
from pathlib import Path

import yaml

ALTERNATIVE = 'ecec_credits_off'

# The three credits ECEC computes itself, set to zero. Everything else is the
# calculator's own law. Each value overrides every year.
CREDITS_OFF = {
    'cdctc.yaml': 'exp_limit:\n  value: 0\n',
    'ctc.yaml': (
        'value_young:\n  value: [0, 0]\n  remove_indexation: true\n'
        'bonus_young:\n  value: [0, 0]\n'
        'value_old:\n  value: [0, 0]\n  remove_indexation: true\n'
        'value_other:\n  value: 0\n'
        'min_refund_young:\n  value: 0\n'
        'min_refund_old:\n  value: 0\n'
    ),
    'eitc.yaml': ''.join(f'pi_rate_{k}:\n  value: 0\n' for k in range(4)),
}


# Child care credit alone off: the parity checks' second law
CDCTC_OFF = {'cdctc.yaml': CREDITS_OFF['cdctc.yaml']}
ALTERNATIVES = {ALTERNATIVE: CREDITS_OFF, 'ecec_cdctc_off': CDCTC_OFF}


def load_config(path='config/tax_shells.yaml'):
    return yaml.safe_load(Path(path).read_text())


def folder_hash(folder):
    """SHA-256 over the names and contents of a folder's files."""
    digest = hashlib.sha256()
    for f in sorted(p for p in Path(folder).rglob('*') if p.is_file()):
        digest.update(f.relative_to(folder).as_posix().encode())
        digest.update(f.read_bytes())
    return digest.hexdigest()


def pin(work_dir, config):
    repo, commit = config['calculator']['repo'], config['calculator']['commit']
    target = Path(work_dir) / 'calculator'
    stamp = target / 'PINNED_COMMIT'
    if stamp.exists():
        found = stamp.read_text().strip()
        if found != commit:
            sys.exit(f'{target} holds commit {found}, config/tax_shells.yaml names {commit}. '
                     'Delete that folder and rerun.')
    else:
        target.mkdir(parents=True)
        # safe.directory: repo belongs to another user, git refuses it otherwise
        archive = subprocess.Popen(['git', '-c', f'safe.directory={repo}', '-C', repo, 'archive', commit],
                                   stdout=subprocess.PIPE)
        subprocess.run(['tar', '-x', '-C', str(target)], stdin=archive.stdout, check=True)
        if archive.wait() != 0:
            sys.exit(f'git archive of {commit} from {repo} failed')
        stamp.write_text(commit + '\n')
    # Outside these folders nothing is written into the extracted copy
    for folder, files in ALTERNATIVES.items():
        law = target / 'config/scenarios/tax_law/alternatives' / folder
        law.mkdir(exist_ok=True)
        for name, text in files.items():
            (law / name).write_text('---\n\n' + text)
        print(f'Calculator {commit} at {target}; law {folder} {folder_hash(law)[:12]}')
    return target


if __name__ == '__main__':
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    pin(sys.argv[1], load_config())
