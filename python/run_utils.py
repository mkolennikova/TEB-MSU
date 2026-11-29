"""Run TEB-MSU commands from Python or a notebook and save their logs."""

import codecs
from collections import deque
from html import escape
import os
import re
import subprocess
from time import monotonic


def _log_records(stream, log):
    """Preserve the raw log and yield complete display lines, including CR updates."""
    decoder = codecs.getincrementaldecoder('utf-8')(errors='replace')
    pending = ''
    for chunk in iter(lambda: stream.read1(8192), b''):
        log.write(chunk)
        log.flush()
        lines = re.split(r'[\r\n]', pending + decoder.decode(chunk))
        pending = lines.pop()
        yield from (line for line in lines if line)
    tail = pending + decoder.decode(b'', final=True)
    if tail:
        yield tail


def _notebook_display(message):
    try:
        from IPython import get_ipython
        from IPython.display import HTML, display
    except ImportError:
        return None
    shell = get_ipython()
    if shell is None or getattr(shell, 'kernel', None) is None:
        return None
    handle = display(HTML(f'<pre>{escape(message)}</pre>'), display_id=True)

    def update(text):
        handle.update(HTML(f'<pre>{escape(text)}</pre>'))

    return update


def run_model(exe_path, log_file, num_lines=5, cwd=None, args=None,
              update_every_n_lines=5, use_carriage_return_handling=False, *,
              env=None, quiet=False):
    """Run a command and return its exit code.

    `args` are passed to the executable, `cwd` sets the working directory,
    and `env` supplies the child environment. Stdout and stderr are saved
    together in `log_file` in both modes.

    In a notebook the last `num_lines` records appear in one live display.
    Updates are batched by `update_every_n_lines`. The legacy
    `use_carriage_return_handling` flag requests updates for each progress
    record, subject to the same display rate limit. With `quiet=True`, the
    process writes directly to the log and nothing is displayed.
    """
    cmd = [exe_path, *(args or ())]
    with open(log_file, 'wb') as log:
        if quiet:
            return subprocess.run(cmd, cwd=cwd, env=env, stdout=log,
                                  stderr=subprocess.STDOUT).returncode

        last_lines = deque(maxlen=num_lines)
        update = _notebook_display(f'Running {os.path.basename(exe_path)}…')
        batch = 1 if use_carriage_return_handling else max(1, update_every_n_lines)
        new_lines = 0
        last_refresh = 0.0
        with subprocess.Popen(cmd, cwd=cwd, env=env, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT) as process:
            try:
                for line in _log_records(process.stdout, log):
                    last_lines.append(line)
                    new_lines += 1
                    now = monotonic()
                    if update is not None and new_lines >= batch and now - last_refresh >= 0.25:
                        update('\n'.join(last_lines))
                        new_lines, last_refresh = 0, now
                return_code = process.wait()
            except KeyboardInterrupt:
                process.terminate()
                raise

    summary = f'Process finished (return code {return_code}). Full log saved to {log_file}.'
    if update is None:
        print(summary)
    else:
        update('\n'.join([*last_lines, '', summary]))
    return return_code


# Existing notebooks can continue to use the previous name.
run_in_cell = run_model
