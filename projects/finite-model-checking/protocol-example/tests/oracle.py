"""Independent tuple/set semantics for the two-message bounded channel."""
from collections import deque
from dataclasses import dataclass, replace
import json

@dataclass(frozen=True)
class State:
    received: tuple = ()
    packets: tuple = (None, None)
    acknowledged: frozenset = frozenset()
    replies: frozenset = frozenset()

def edges(s, mode):
    for message in range(2):
        for slot in range(2):
            if s.packets[slot] is None and message not in s.acknowledged:
                p = list(s.packets); p[slot] = message
                yield 'send', message * 2 + slot, replace(s, packets=tuple(p))
    for slot, message in enumerate(s.packets):
        if message is not None:
            p = list(s.packets); p[slot] = None
            accept = message == len(s.received) or (mode == 1 and message in s.received) or mode == 2
            received = s.received + (message,) if accept else s.received
            replies = s.replies | {message} if accept or message in s.received else s.replies
            yield 'receive', slot, replace(s, packets=tuple(p), received=received, replies=frozenset(replies))
    for slot, message in enumerate(s.packets):
        if message is not None and s.packets[1-slot] is None:
            p = list(s.packets); p[1-slot] = message
            yield 'duplicate', slot, replace(s, packets=tuple(p))
    for slot, message in enumerate(s.packets):
        if message is not None:
            p = list(s.packets); p[slot] = None
            yield 'drop', slot, replace(s, packets=tuple(p))
    for action in ('ack', 'drop_ack'):
        for message in range(2):
            if message in s.replies:
                yield action, message, replace(s, replies=s.replies-{message}, acknowledged=s.acknowledged|{message} if action == 'ack' else s.acknowledged)

def failure(s):
    if len(set(s.received)) != len(s.received): return 'at_most_once'
    if s.received != tuple(range(len(s.received))): return 'in_order'

def fields(s):
    return [sum(1 << x for x in s.acknowledged), len(s.received), *(s.received + (-1, -1))[:2], *(-1 if x is None else x for x in s.packets), sum(1 << x for x in s.replies)]

def explore(mode):
    start = State(); parents = {start: None}; queue = deque([start])
    while queue:
        s = queue.popleft()
        reason = failure(s)
        if reason:
            path=[]; current=s
            while parents[current] is not None:
                prev, action, arg, ordinal = parents[current]
                path.append((action,arg,ordinal,fields(current))); current=prev
            return {'mode':mode,'visited':len(parents),'outcome':'invariant','name':reason,'initial':fields(start),'steps':list(reversed(path))}
        successors = list(edges(s,mode))
        if not successors:
            assert s.received==(0,1) and s.acknowledged=={0,1} and s.packets==(None,None) and not s.replies, s
        for ordinal,(action,arg,nxt) in enumerate(successors):
            if nxt not in parents:
                parents[nxt]=(s,action,arg,ordinal); queue.append(nxt)
    return {'mode':mode,'visited':len(parents),'outcome':'complete','name':'-','steps':[]}

if __name__ == '__main__':
    print(json.dumps([explore(m) for m in range(3)],indent=2))

# Optional conformance check: pass the built protocol-example executable.
# Ordinary Felis builds/tests do not depend on Python.
if __name__ == '__main__':
    import subprocess,sys
    if len(sys.argv)==2:
        result=subprocess.run([sys.argv[1]],capture_output=True,text=True,timeout=30,check=True)
        assert not result.stderr, result.stderr
        actual=result.stdout.splitlines(); expected=[]
        for mode in range(3):
            r=explore(mode)
            expected.append(f"report {mode} {r['visited']} {r['outcome']} {r['name']} {len(r['steps'])}")
            if r['steps']:
                expected.append('state '+' '.join(map(str,r['initial'])))
                for action,arg,ordinal,state in r['steps']:
                    expected.append(f'step {action} {arg} '+' '.join(map(str,state)))
        assert actual==expected, (actual,expected)
        print('all three reports and complete shortest traces agree with independent oracle')
