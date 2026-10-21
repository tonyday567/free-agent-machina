# fifo_probe.py — reference probe for the bus IPC premise (coffee loom/fifo-premise.md).
# 2026-10-22: first battery (atomicity / ordering / throughput, fifo vs dgram vs flock+append),
# mac + PC. Haskell reproduction and circuits-meter numbers pending — see the card.
import os, re, socket, sys, tempfile, threading, time

# Line format: "<w>:<seq>:" + "p"*pad, exactly `size` bytes incl "\n".
# One syscall per line — the daemon protocol's shape.

def mkline(w, seq, size):
    head = f"{w}:{seq}:"
    return (head + "p" * (size - len(head) - 1) + "\n").encode()

GOOD = re.compile(rb"^(\d+):(\d+):p*$")

def tally(res, line):
    m = GOOD.match(line)
    if not m:
        res["torn"] += 1
        return
    w, seq = int(m.group(1)), int(m.group(2))
    if w in res["last"] and seq <= res["last"][w]:
        res["seq_viol"] += 1
    res["last"][w] = seq
    res["ok"] += 1

def fifo_reader(path, res):
    fd = os.open(path, os.O_RDONLY)  # blocks until first writer
    f = os.fdopen(fd, "rb", buffering=0)
    buf = b""
    while True:
        chunk = f.read(1 << 16)
        if not chunk:
            break  # EOF: every writer closed
        buf += chunk
        while b"\n" in buf:
            line, buf = buf.split(b"\n", 1)
            tally(res, line)
    if buf:
        tally(res, buf)

def fifo_run(size, nw=4, nl=2000):
    path = tempfile.mktemp(suffix=".fifo")
    os.mkfifo(path)
    res = {"ok": 0, "torn": 0, "seq_viol": 0, "last": {}}
    rt = threading.Thread(target=fifo_reader, args=(path, res))
    rt.start()
    t0 = time.monotonic()
    def writer(w):
        fd = os.open(path, os.O_WRONLY)
        for s in range(nl):
            os.write(fd, mkline(w, s, size))
        os.close(fd)
    ts = [threading.Thread(target=writer, args=(w,)) for w in range(nw)]
    for t in ts: t.start()
    for t in ts: t.join()
    dt = time.monotonic() - t0
    rt.join(timeout=10)
    os.unlink(path)
    return dt, res

def dgram_run(size, nw=4, nl=2000):
    path = tempfile.mktemp(suffix=".sock")
    srv = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
    srv.bind(path)
    res = {"ok": 0, "torn": 0, "seq_viol": 0, "last": {}}
    expect = nw * nl
    def reader():
        srv.settimeout(3.0)
        while res["ok"] + res["torn"] < expect:
            try:
                data = srv.recv(1 << 17)
            except socket.timeout:
                res["dropped"] = expect - res["ok"] - res["torn"]
                return
            tally(res, data.rstrip(b"\n"))
    rt = threading.Thread(target=reader)
    rt.start()
    t0 = time.monotonic()
    def writer(w):
        c = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
        for s in range(nl):
            c.sendto(mkline(w, s, size), path)
        c.close()
    ts = [threading.Thread(target=writer, args=(w,)) for w in range(nw)]
    for t in ts: t.start()
    for t in ts: t.join()
    dt = time.monotonic() - t0
    rt.join(timeout=10)
    os.unlink(path)
    return dt, res

def append_bench(size=1024, nw=4, nl=5000):
    import fcntl
    path = tempfile.mktemp(suffix=".log")
    open(path, "w").close()
    t0 = time.monotonic()
    def writer(w):
        for s in range(nl):
            with open(path, "ab") as f:
                fcntl.flock(f, fcntl.LOCK_EX)
                f.write(mkline(w, s, size))
    ts = [threading.Thread(target=writer, args=(w,)) for w in range(nw)]
    for t in ts: t.start()
    for t in ts: t.join()
    dt = time.monotonic() - t0
    n = sum(1 for _ in open(path, "rb"))
    os.unlink(path)
    return dt, n

if __name__ == "__main__":
    print(f"platform: {os.uname().sysname} {os.uname().machine}")
    for size in (400, 2000, 8000, 70000):
        dt, res = fifo_run(size)
        print(f"fifo size={size:6d}  ok={res['ok']:5d} torn={res['torn']:4d} seq_viol={res['seq_viol']:3d}  ({dt:.2f}s)")
    dt, res = fifo_run(1024, nw=4, nl=20000)
    print(f"fifo throughput 1KB: {4*20000/dt:,.0f} lines/s (torn={res['torn']})")
    dt, res = dgram_run(1024, nw=4, nl=20000)
    print(f"dgram throughput 1KB: {4*20000/dt:,.0f} msgs/s (ok={res['ok']} torn={res['torn']} seq_viol={res['seq_viol']})")
    dt, res = dgram_run(70000, nw=4, nl=2000)
    print(f"dgram size=70000: ok={res['ok']} torn={res['torn']} seq_viol={res['seq_viol']} ({dt:.2f}s)")
    dt, n = append_bench()
    print(f"flock+append 1KB: {4*5000/dt:,.0f} lines/s (lines={n})")
