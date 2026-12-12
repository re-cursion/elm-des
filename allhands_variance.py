"""Throughput variance caused by synchronised all-hands meetings.

Self-contained re-implementation of the model in
various/python/universal_scalability_law/usl2.ipynb (pysim):
Source -> Dispatcher (capacity 1, mean 2) -> Workers (n, exponential service, mean 30).

Meeting variants:
  none      no meetings
  notebook  original AllHands: requests workers one by one, FIFO behind jobs
  priority  meeting call jumps the queue (PriorityResource)
  switch    per-job switching time (no meeting)

Usage: python allhands_variance.py [seeds]
Requires: simpy numpy
"""
import random as rnd
import sys
import numpy as np
import simpy

T = 2000          # simulated time per run
SERVICE = 30.0
DISPATCH = 2.0
PERIOD = 500.0    # mean time from meeting end to next call


def ex(mean):
    return rnd.expovariate(1.0 / mean) if mean else 0.0


def run(n, mode="none", dur=0.0, switch=0.0, seed=0, horizon=T):
    rnd.seed(seed)
    env = simpy.Environment()
    prio = mode == "priority"
    workers = (simpy.PriorityResource if prio else simpy.Resource)(env, capacity=n)
    disp = simpy.Resource(env, capacity=1)
    busy = [0.0]
    started = [0]

    def worker():
        with (workers.request(priority=0) if prio else workers.request()) as r:
            yield r
            if switch:
                yield env.timeout(switch)
            t = ex(SERVICE)
            yield env.timeout(t)
            busy[0] += t

    def dispatch():
        with disp.request() as r:
            yield r
            env.process(worker())
            yield env.timeout(ex(DISPATCH))

    def source():
        while True:
            with disp.request() as r:
                yield r
            env.process(dispatch())

    def meeting_notebook(remaining):
        if remaining == 0:
            started[0] += 1
            yield env.timeout(ex(dur))
        else:
            with workers.request() as r:
                yield r
                yield env.process(meeting_notebook(remaining - 1))

    def all_hands():
        while True:
            yield env.timeout(ex(PERIOD))
            if mode == "notebook":
                yield env.process(meeting_notebook(n))
            else:
                reqs = [workers.request(priority=-1) for _ in range(n)]
                yield env.all_of(reqs)
                started[0] += 1
                yield env.timeout(ex(dur))
                for r in reqs:
                    workers.release(r)

    env.process(source())
    if mode in ("notebook", "priority") and dur:
        env.process(all_hands())
    env.run(until=horizon)
    return busy[0] / horizon, started[0]


def stats(n, seeds, **kw):
    r = np.array([run(n, seed=s, **kw) for s in range(seeds)])
    return r[:, 0].mean(), r[:, 0].std(), r[:, 1].mean()


def predict(base_mean, base_std, d, n, horizon):
    """mean ~ C(1-f); std ~ C f (1-f)/sqrt(N) (+ baseline noise), fixed-length meetings."""
    gather = SERVICE * (sum(1.0 / k for k in range(1, n + 1)) - 1.0)
    lost = d + gather
    f = lost / (PERIOD + lost)
    big_n = horizon / (PERIOD + lost)
    return base_mean * (1 - f), float(np.hypot(base_mean * f * (1 - f) / np.sqrt(big_n), base_std))


if __name__ == "__main__":
    seeds = int(sys.argv[1]) if len(sys.argv) > 1 else 100
    n = 14
    m0, s0, _ = stats(n, seeds)
    print(f"n={n} baseline            mean={m0:6.2f} std={s0:5.2f}")
    for label, kw in [
        ("notebook d=5", dict(mode="notebook", dur=5)),
        ("notebook d=50", dict(mode="notebook", dur=50)),
        ("priority d=5", dict(mode="priority", dur=5)),
        ("priority d=50", dict(mode="priority", dur=50)),
        ("priority d=200", dict(mode="priority", dur=200)),
        ("switch 3 per job", dict(switch=3)),
        ("switch 10 per job", dict(switch=10)),
    ]:
        m, s, st = stats(n, seeds, **kw)
        extra = ""
        if kw.get("mode") == "priority":
            pm, ps = predict(m0, s0, kw["dur"], n, T)
            extra = f"  formula mean={pm:5.2f} std={ps:4.2f}"
        print(f"n={n} {label:18} mean={m:6.2f} std={s:5.2f} meetings_started/run={st:4.2f}{extra}")
