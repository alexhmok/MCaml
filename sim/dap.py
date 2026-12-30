#!/usr/bin/env python3
"""Debug Adapter Protocol (DAP) front end for sim/debug.py.

    python3 sim/dap.py          # speaks DAP on stdin/stdout

VS Code (tools/vscode-mcaml, debug type "mcaml") starts this as the debug
adapter. It reuses sim/debug.py's engine (`Debugger`): frames, stop
points, breakpoints, variable lookup and reverse execution by replay are
the CLI debugger's; this file only maps DAP requests onto them.

Launch arguments (launch.json):
  function     entry function to run (required), e.g. "driver"
  args         integer arguments, put in param_0.. (default [])
  outDir       directory of a MCAML_DEBUG_INFO=1 build to run
  program      a .mcaml file to compile first (MCAML_DEBUG_INFO=1) into
               outDir (or a temporary directory if outDir is not given)
  compiler     the mcaml binary (default: <repo>/mcaml)
  env          extra environment for the compile, e.g.
               {"MCAML_LOOP_ITER_LIMIT": "2"}
  chainLimit   maxCommandChainLength (0 = unlimited; default: sim's)
  noDebugInfo  ignore debuginfo.json (location-only debugging)
  stopOnEntry  stop at the first source line
  cwd          directory relative `# file:line` markers resolve against
               (a build compiled from stdin or a relative path)

Supported: breakpoints (source lines and function names), continue,
next, stepIn, stepOut, stepBack and reverseContinue (by deterministic
replay, see debug.py), one thread, logical stack frames with source
positions, a Locals scope (source names from debuginfo.json) and a
Scores scope (every raw score), evaluate (debug.py's `print`: names,
`$rN`/score names, `!ref`). A maxCommandChainLength overrun stops with
reason "exception" (description "Chain limit reached"); continuing drops
the rest of the chain, as vanilla does. Text the program `say`s goes to
the debug console as stdout output.

The engine is synchronous (it stops inside sim.py's trace hook), so the
adapter is single-threaded: requests are served from inside the stop. A
`pause` request is therefore not supported.
"""
from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import debug  # noqa: E402
import layout  # noqa: E402

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
THREAD = 1
SCORES_REF = 1
LOCALS_BASE = 1000      # locals of frame id k: LOCALS_BASE + k

_CONTROL = (debug._Quit, debug._Restart, debug._ScanDone)


class AdapterError(Exception):
    pass


class DapDebugger(debug.Debugger):
    """debug.Debugger with DAP I/O: output becomes `output` events, a stop
    becomes a `stopped` event followed by serving requests until one
    resumes the program."""

    def __init__(self, server, outdir, entry, args, use_info, chain_limit,
                 cwd):
        super().__init__(outdir, entry, args, use_info, chain_limit)
        self.server = server
        self.cwd = cwd
        self.interactive = False
        self.capture = None     # list collecting out() lines (evaluate)
        self.first_stop = False
        self._real: dict[str, str] = {}

    def out(self, s: str = '') -> None:
        if self.silent:
            return
        if self.capture is not None:
            self.capture.append(s)
            return
        cat = 'stdout' if s.startswith(('[say] ', '[chat] ')) else 'console'
        self.server.event('output', {'category': cat, 'output': s + '\n'})

    def real(self, path: str) -> str:
        r = self._real.get(path)
        if r is None:
            r = self._real[path] = os.path.realpath(path)
        return r

    def bp_matches(self, bp: dict, marker) -> bool:
        """A DAP breakpoint carries the editor's absolute path; a marker
        names the file as the compiler was given it (absolute, or relative
        to the compile's cwd)."""
        file, line = marker
        if bp.get('line') != line:
            return False
        f = bp['file']
        if f is None or file == f:
            return True
        if os.path.isabs(file):
            return self.real(file) == self.real(f)
        return f.endswith('/' + file) or file.endswith('/' + f)

    def source_path(self, file: str) -> str | None:
        if os.path.isabs(file):
            return file
        p = os.path.join(self.cwd, file)
        return os.path.abspath(p) if os.path.exists(p) else None

    def stop(self, reason, cmd=None, show_src=True, kind='step',
             bp=None) -> None:
        self.cur_ev = self.ev
        fs = self.frames()
        self.sel = len(fs) - 1
        if cmd is not None:
            self.out(f'{fs[-1].phys[-1].name}: {cmd}')
        body = {'threadId': THREAD, 'allThreadsStopped': True}
        if kind == 'breakpoint':
            body['reason'] = ('function breakpoint' if 'fn' in bp
                              else 'breakpoint')
            body['hitBreakpointIds'] = [bp['id']]
        elif kind == 'chain-limit':
            w = self.world
            body['reason'] = 'exception'
            body['description'] = 'Chain limit reached'
            body['text'] = (f'maxCommandChainLength {w.chain_limit} used up; '
                            'the next command would overrun it')
        elif self.first_stop:
            body['reason'] = 'entry'
        else:
            body['reason'] = 'step'
        self.first_stop = False
        self.server.event('stopped', body)
        self.repl(stopped=True)

    def repl(self, stopped: bool) -> None:
        self.server.serve(stopped)


class Server:
    def __init__(self, rd, wr):
        self.rd = rd
        self.wr = wr
        self.seq = 1
        self.dbg: DapDebugger | None = None
        self.launch_args: dict = {}
        self.tmpdir = None
        self.done = False
        self.ran = False

    # ---- wire ----

    def send(self, msg: dict) -> None:
        msg['seq'] = self.seq
        self.seq += 1
        data = json.dumps(msg).encode()
        self.wr.write(b'Content-Length: %d\r\n\r\n' % len(data) + data)
        self.wr.flush()

    def event(self, ev: str, body: dict | None = None) -> None:
        m = {'type': 'event', 'event': ev}
        if body is not None:
            m['body'] = body
        self.send(m)

    def respond(self, req: dict, body=None, ok=True, message=None) -> None:
        m = {'type': 'response', 'request_seq': req['seq'], 'success': ok,
             'command': req['command']}
        if body is not None:
            m['body'] = body
        if message is not None:
            m['message'] = message
        self.send(m)

    def read(self) -> dict | None:
        length = None
        while True:
            line = self.rd.readline()
            if not line:
                return None
            line = line.strip()
            if not line:
                if length is not None:
                    break
                continue
            k, _, v = line.decode().partition(':')
            if k.strip().lower() == 'content-length':
                length = int(v.strip())
        body = self.rd.read(length)
        if len(body) < length:
            return None
        return json.loads(body)

    # ---- request loop ----

    def serve(self, stopped: bool) -> None:
        """Serve requests. While the program is stopped, return when a
        request resumes it; otherwise run until disconnect."""
        while not self.done:
            req = self.read()
            if req is None:
                self.done = True
                if stopped:
                    self.dbg.quitting = True
                    raise debug._Quit()
                return
            if req.get('type') != 'request':
                continue
            cmd = req['command']
            h = getattr(self, 'req_' + cmd, None)
            if h is None:
                self.respond(req, ok=False,
                             message=f'unsupported request "{cmd}"')
                continue
            try:
                resume = h(req, req.get('arguments') or {}, stopped)
            except _CONTROL:
                raise
            except (AdapterError, ValueError, KeyError, OSError) as e:
                self.respond(req, ok=False, message=str(e))
                continue
            if resume and stopped:
                return

    def need_stopped(self, stopped: bool) -> None:
        if not stopped:
            raise AdapterError('the program is not stopped')

    # ---- session ----

    def req_initialize(self, req, a, stopped):
        self.respond(req, {
            'supportsConfigurationDoneRequest': True,
            'supportsFunctionBreakpoints': True,
            'supportsStepBack': True,
            'supportsEvaluateForHovers': True,
            'supportsTerminateRequest': True,
            'supportsSteppingGranularity': True,
        })

    def req_launch(self, req, a, stopped):
        if self.dbg is not None:
            raise AdapterError('already launched')
        entry = a.get('function')
        if not entry:
            raise AdapterError('launch: "function" (the entry function) '
                               'is required')
        outdir = a.get('outDir')
        program = a.get('program')
        if program:
            program = os.path.abspath(program)
            if not outdir:
                outdir = self.tmpdir = tempfile.mkdtemp(prefix='mcaml_dap_')
            mcaml = a.get('compiler') or os.path.join(REPO, 'mcaml')
            env = dict(os.environ, MCAML_DEBUG_INFO='1')
            env.update({k: str(v) for k, v in (a.get('env') or {}).items()})
            r = subprocess.run([mcaml, program, '-o', outdir], env=env,
                               capture_output=True, text=True,
                               cwd=os.path.dirname(program))
            if r.returncode != 0:
                raise AdapterError(f'compile failed: {program}\n'
                                   f'{r.stderr.strip()}')
        if not outdir:
            raise AdapterError('launch: give "outDir" (a MCAML_DEBUG_INFO=1 '
                               'build) or "program" (a .mcaml to compile)')
        if not os.path.isdir(outdir):
            raise AdapterError(f'no build directory {outdir}')
        phys = layout.files(outdir).get(entry, entry)
        if not os.path.exists(os.path.join(outdir, f'{phys}.mcfunction')):
            raise AdapterError(f'no function "{entry}" in {outdir}')
        cl = a.get('chainLimit')
        chain_limit = 'default' if cl is None else (int(cl) or None)
        self.dbg = DapDebugger(self, outdir, phys,
                               [int(x) for x in a.get('args') or []],
                               not a.get('noDebugInfo'), chain_limit,
                               a.get('cwd') or os.getcwd())
        self.launch_args = a
        self.respond(req)
        if self.dbg.info is None:
            self.dbg.out('(no debuginfo.json: location-only debugging; '
                         'variables by raw score name)')
        # Configuration requests (breakpoints) need the build, so the
        # adapter only now reports that it is ready for them.
        self.event('initialized')

    def req_configurationDone(self, req, a, stopped):
        self.respond(req)
        if self.dbg is None or self.ran:
            return False
        self.ran = True
        d = self.dbg
        d.first_stop = stop_first = bool(self.launch_args.get('stopOnEntry'))
        d.launch(stop_first=stop_first)
        if not self.done:
            self.event('exited', {'exitCode':
                                  d.world.scores.get('$ret', 0)})
            self.event('terminated')
        return False

    def finish_session(self, req, stopped):
        self.respond(req)
        self.done = True
        if stopped:
            self.dbg.quitting = True
            raise debug._Quit()
        return False

    def req_disconnect(self, req, a, stopped):
        return self.finish_session(req, stopped)

    def req_terminate(self, req, a, stopped):
        if stopped:
            self.event('terminated')
        return self.finish_session(req, stopped)

    # ---- breakpoints ----

    def req_setBreakpoints(self, req, a, stopped):
        d = self.dbg
        if d is None:
            raise AdapterError('launch first')
        path = a['source'].get('path') or a['source'].get('name')
        lines = [b['line'] for b in a.get('breakpoints') or []] or \
            a.get('lines') or []
        d.bps = [b for b in d.bps if b.get('dap_src') != path]
        res = []
        marked = d.marked_lines()
        for ln in lines:
            bp = {'id': d.bp_next, 'spec': f'{path}:{ln}', 'hits': 0,
                  'file': path, 'line': ln, 'dap_src': path}
            d.bp_next += 1
            d.bps.append(bp)
            ok = any(d.bp_matches(bp, m) for m in marked)
            r = {'id': bp['id'], 'verified': ok, 'line': ln}
            if not ok:
                r['message'] = ('no code is marked for this line (e.g. a '
                                'line holding only a variable or literal)')
            res.append(r)
        self.respond(req, {'breakpoints': res})

    def req_setFunctionBreakpoints(self, req, a, stopped):
        d = self.dbg
        if d is None:
            raise AdapterError('launch first')
        d.bps = [b for b in d.bps if 'fn' not in b]
        known = layout.files(d.outdir)
        res = []
        for fb in a.get('breakpoints') or []:
            bp = {'id': d.bp_next, 'spec': fb['name'], 'hits': 0,
                  'fn': fb['name']}
            d.bp_next += 1
            d.bps.append(bp)
            r = {'id': bp['id'], 'verified': fb['name'] in known}
            if not r['verified']:
                r['message'] = f'no function "{fb["name"]}"'
            res.append(r)
        self.respond(req, {'breakpoints': res})

    def req_setExceptionBreakpoints(self, req, a, stopped):
        self.respond(req, {'breakpoints': []})

    # ---- execution control ----

    def resume(self, req, stopped, mode, depth=None):
        self.need_stopped(stopped)
        d = self.dbg
        self.respond(req, {'allThreadsContinued': True}
                     if req['command'] == 'continue' else None)
        d.mode = mode
        if mode == 'next':
            d.mode_depth = len(d.frames())
        elif mode == 'finish':
            fs = d.frames()
            d.mode_depth = len(fs)
            d.finish_from = f'#0  {d.where(fs[-1])}'
        return True

    @staticmethod
    def granular(a, mode):
        return 'stepi' if a.get('granularity') == 'instruction' else mode

    def req_continue(self, req, a, stopped):
        return self.resume(req, stopped, 'continue')

    def req_next(self, req, a, stopped):
        return self.resume(req, stopped, self.granular(a, 'next'))

    def req_stepIn(self, req, a, stopped):
        return self.resume(req, stopped, self.granular(a, 'step'))

    def req_stepOut(self, req, a, stopped):
        self.need_stopped(stopped)
        if len(self.dbg.frames()) <= 1:
            raise AdapterError('step out is not meaningful in the '
                               'outermost frame')
        return self.resume(req, stopped, 'finish')

    def reverse(self, req, stopped, kind):
        self.need_stopped(stopped)
        d = self.dbg
        self.respond(req)
        plan = d.capture_reverse(kind)
        d.quitting = True
        raise debug._Restart(kind, plan)

    def req_stepBack(self, req, a, stopped):
        return self.reverse(req, stopped, self.granular(a, 'step'))

    def req_reverseContinue(self, req, a, stopped):
        return self.reverse(req, stopped, 'continue')

    # ---- inspection ----

    def req_threads(self, req, a, stopped):
        self.respond(req, {'threads': [{'id': THREAD, 'name': 'main'}]})

    def frame(self, fid):
        """Logical frame for DAP frame id [fid] (1 = innermost)."""
        fs = self.dbg.frames()
        k = int(fid) - 1
        if not 0 <= k < len(fs):
            raise AdapterError(f'no frame {fid}')
        return fs[len(fs) - 1 - k]

    def req_stackTrace(self, req, a, stopped):
        self.need_stopped(stopped)
        d = self.dbg
        fs = list(reversed(d.frames()))
        start = a.get('startFrame') or 0
        n = a.get('levels') or len(fs)
        out = []
        for k, fr in enumerate(fs[start:start + n], start):
            f = {'id': k + 1, 'name': fr.fn, 'line': 0, 'column': 0}
            if fr.marker is not None:
                file, line = fr.marker
                f['line'], f['column'] = line, 1
                src = {'name': os.path.basename(file)}
                p = d.source_path(file)
                if p is not None:
                    src['path'] = p
                f['source'] = src
            else:
                f['presentationHint'] = 'subtle'
            out.append(f)
        self.respond(req, {'stackFrames': out, 'totalFrames': len(fs)})

    def req_scopes(self, req, a, stopped):
        self.need_stopped(stopped)
        fid = int(a['frameId'])
        self.frame(fid)
        self.respond(req, {'scopes': [
            {'name': 'Locals', 'presentationHint': 'locals',
             'variablesReference': LOCALS_BASE + fid, 'expensive': False},
            {'name': 'Scores', 'presentationHint': 'registers',
             'variablesReference': SCORES_REF, 'expensive': False},
        ]})

    def req_variables(self, req, a, stopped):
        self.need_stopped(stopped)
        d = self.dbg
        ref = int(a['variablesReference'])
        vs = []
        if ref == SCORES_REF:
            for k in sorted(d.world.scores):
                vs.append({'name': k, 'value': str(d.world.scores[k]),
                           'evaluateName': k, 'variablesReference': 0})
        elif ref > LOCALS_BASE:
            fr = self.frame(ref - LOCALS_BASE)
            for n, s in d.visible(fr):
                vs.append({'name': n, 'value': str(d.var_value(fr, n, s)),
                           'type': s, 'evaluateName': n,
                           'variablesReference': 0})
        self.respond(req, {'variables': vs})

    def req_evaluate(self, req, a, stopped):
        self.need_stopped(stopped)
        d = self.dbg
        expr = a['expression'].strip()
        fr = self.frame(a['frameId']) if a.get('frameId') else d.frames()[-1]
        if not expr:
            raise AdapterError('empty expression')
        d.capture = []
        try:
            d.print_var(expr, fr)
            got = d.capture
        finally:
            d.capture = None
        vals = []
        for line in got:
            m = re.match(r'^(\S+) = (.*?)(?:  \((\S+)\))?$', line)
            if not m:
                raise AdapterError(line)
            vals.append(m.group(2) if len(got) == 1 else line)
        self.respond(req, {'result': '\n'.join(vals),
                           'variablesReference': 0})


def main() -> int:
    rd, wr = sys.stdin.buffer, sys.stdout.buffer
    # Anything printed by mistake must not corrupt the protocol stream.
    sys.stdout = sys.stderr
    srv = Server(rd, wr)
    try:
        srv.serve(stopped=False)
    except debug._Quit:
        pass
    finally:
        if srv.tmpdir:
            shutil.rmtree(srv.tmpdir, ignore_errors=True)
    return 0


if __name__ == '__main__':
    sys.exit(main())
