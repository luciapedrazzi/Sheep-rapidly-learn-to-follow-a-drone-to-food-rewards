### Data frames description ###

# df_flock.csv

Flock-level behaviour while following the drone. Each row represents a complete trial for Phases 1, 2, and 4, or a discrete drone movement step (take-off to first trough, or first to second trough) for Phase 3. Variables include flock engagement (perc), accuracy (acc), approach latency (lag1), and cohesion latency (lag2).

# df_ind.csv

Individual-level behaviour while following the drone. Each row represents a single observation for an individual. The variable perc_type specifies the behavioural metric (where a_part identifies engagement and b_init identifies leadership), and the perc column contains the corresponding value.