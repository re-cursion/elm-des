# Why total service time varies so much: synchronised stoppage

Notes from comparing the pysim model (`various/python/universal_scalability_law/usl2.ipynb`)
with elm-des. Experiment script: `experiments/allhands_variance.py`.

## Summary

- The large variance in pysim comes from **shared, synchronised stoppage**: all workers
  are stopped at once by the same event (all-hands meeting).
- Delays that hit workers **independently** (switching time on every task) lower throughput
  but add almost no variance. They average out over hundreds of jobs per run.
- elm-des cannot show the effect because its meeting never makes workers wait for each other.

## Why elm-des does not reproduce it

- `InterruptStarted` only sets `halted` on workers. A busy worker finishes its job and then
  stops pulling. Nobody waits for the others, so no capacity is lost while "gathering".
- A full output queue with `Block` makes the job vanish (`tryQueues`, `WasBlocked`), so a stalled
  stage never backs up into the previous one.
- Meetings are scheduled at fixed times (`scheduledEvents`), which removes the random timing
  that drives the spread.
- `Ensemble.generateSeeds` advances one random stream by one step per replica, so replicas
  are not independent. Use `Random.independentSeed` or a proper split.
- To reproduce: a meeting call must wait for every worker (each free worker is held until all
  have arrived), and the call must be queued behind or ahead of waiting jobs as in the notebook.

## What happens in the pysim notebook

`AllHands` requests the worker resource one at a time. Each request joins the back of the FIFO
line behind all waiting jobs. Collected workers sit idle, capacity shrinks and the backlog
grows. In 500 seeds per setting only about 2-4 % of runs ever got everyone into a meeting
(n = 2..40). So:

- meeting duration 5 or 50 gives practically the same result,
- the spread comes mainly from *when* the first call happens (random, mean 500, run 2000),
- after the first call capacity stays degraded for the rest of the run.

14 workers, duration 5, 200 seeds:

| Variant | Throughput | Std dev |
|---|---|---|
| No all-hands | 13.5 | 0.19 |
| Notebook all-hands | 8.4 | 2.90 |
| Call jumps the queue (PriorityResource, priority -1) | 11.9 | 0.79 |

## Other mechanisms (14 workers, 300 seeds, call jumps the queue)

| Variant | Throughput | Std dev |
|---|---|---|
| Baseline | 13.5 | 0.19 |
| Meetings, mean 50 | 11.1 | 1.19 |
| Meetings, mean 200 | 9.3 | 2.25 |
| Meetings, mean 500 | 7.5 | 2.94 |
| Switching time 3 on every job | 12.4 | 0.12 |
| Switching time 10 on every job | 10.2 | 0.14 |
| Rare stall of 300 (1 % of jobs) | 12.4 | 0.40 |
| Rare stall of 1000 (1 % of jobs) | 10.8 | 0.91 |

Rule: delays hitting workers independently average out; delays hitting everyone at once do not.
Even fixed-length meetings (200) still give std dev 1.83, so random timing alone matters.

## Formula (fixed-length meetings at random intervals, no catch-up)

```
G = S * (1 + 1/2 + ... + 1/n  - 1)   gathering loss (S = mean service time, 30; G ~ 68 for n = 14)
L = D + G                            stop per meeting (D = meeting length)
f = L / (P + L)                      fraction of time lost (P = mean time from meeting end to next call, 500)
N = T / (P + L)                      meetings per run (T = run length)

mean ~ C * (1 - f)
std  ~ C * f * (1 - f) / sqrt(N)     (add baseline noise as root of summed squares)
```

C = throughput without meetings (about 13.5 for n = 14).

| D | T | Simulated std | Formula std |
|---|---|---|---|
| 50 | 2000 | 1.05 | 1.17 |
| 200 | 2000 | 1.83 | 1.91 |
| 500 | 2000 | 2.33 | 2.46 |
| 50 | 20000 | 0.37 | 0.38 |
| 200 | 20000 | 0.64 | 0.62 |
| 500 | 20000 | 0.81 | 0.80 |

Notes:

- Variance is not proportional to meeting time: it grows roughly with L^2 for short meetings,
  then levels off and falls, because a team that is almost always in meetings is predictably slow.
- The std dev shrinks with longer runs (about 1/sqrt(N)), so the effect is a short-run effect.
- Catch-up condition: with spare capacity (40 workers, D = 200, T = 20000) std dev was
  unchanged (0.21 with or without meetings); the backlog is worked off afterwards.
- The formula does not apply to the original notebook, where the meeting usually never starts.

## Ideas for elm-des

1. Add a "gather" interrupt: a worker that is free joins the meeting and is held until all workers
   have arrived; busy workers join after finishing their job.
2. Make meeting start times random (exponential gaps) and optionally priority over queued jobs.
3. Make `Block` actually stall the producer instead of dropping the job.
4. Fix replica seeding.
5. Test with a fixed job count per run to check the 1/sqrt(N) behaviour.
