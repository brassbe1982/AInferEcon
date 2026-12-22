# Package index

## Token tariffs and nonlinear pricing (tok\_)

- [`tok_batch_saving()`](https://brassbe1982.github.io/AInferEcon/reference/tok_batch_saving.md)
  : Saving from the batch tier
- [`tok_bill()`](https://brassbe1982.github.io/AInferEcon/reference/tok_bill.md)
  : Bill of a set of requests
- [`tok_cache_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_cache_breakeven.md)
  : Break-even of prompt caching
- [`tok_drift()`](https://brassbe1982.github.io/AInferEcon/reference/tok_drift.md)
  : Tokenizer drift and the price of a text unit
- [`tok_effective_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_effective_price.md)
  : Effective price at a usage mix
- [`tok_menu()`](https://brassbe1982.github.io/AInferEcon/reference/tok_menu.md)
  : Menu of three-part tariffs: a calculator
- [`tok_price()`](https://brassbe1982.github.io/AInferEcon/reference/tok_price.md)
  : Token price vector
- [`tok_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tok_sim.md)
  : Simulate token usage with known truth
- [`tok_subscription_breakeven()`](https://brassbe1982.github.io/AInferEcon/reference/tok_subscription_breakeven.md)
  : Break-even of a subscription against pay-per-token
- [`tok_threepart()`](https://brassbe1982.github.io/AInferEcon/reference/tok_threepart.md)
  : Three-part tariff
- [`tok_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tok_truth.md)
  : True values of a tok_sim design
- [`print(`*`<tok_price>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`print(`*`<tok_bill>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`summary(`*`<tok_bill>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`print(`*`<summary.tok_bill>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`print(`*`<tok_cache>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`print(`*`<tok_batch>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`print(`*`<tok_threepart>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`print(`*`<tok_breakeven>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`print(`*`<tok_menu>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`print(`*`<tok_drift>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  [`print(`*`<tok_sim>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/tok-methods.md)
  : Print and summary methods for the tok\_ layer

## Quality-adjusted price indices (idx\_)

- [`idx_capability_map()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md)
  [`idx_capability_table()`](https://brassbe1982.github.io/AInferEcon/reference/idx_capability_map.md)
  : Map from posted model ids to the ids of the capability table
- [`idx_compare()`](https://brassbe1982.github.io/AInferEcon/reference/idx_compare.md)
  : Compare price indices side by side, without mixing concepts
- [`idx_decline_rate()`](https://brassbe1982.github.io/AInferEcon/reference/idx_decline_rate.md)
  : Decline rate of a price index, or of a published number
- [`idx_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/idx_frontier.md)
  : Frontier price index at a capability bar
- [`idx_hedonic()`](https://brassbe1982.github.io/AInferEcon/reference/idx_hedonic.md)
  : Hedonic (time-dummy) price index
- [`idx_matched()`](https://brassbe1982.github.io/AInferEcon/reference/idx_matched.md)
  : Matched-model price index (Jevons or Tornqvist chain)
- [`print(`*`<idx_index>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`summary(`*`<idx_index>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`print(`*`<summary.idx_index>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`as.data.frame(`*`<idx_index>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`print(`*`<idx_rate>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`as.data.frame(`*`<idx_rate>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`print(`*`<idx_compare>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`as.data.frame(`*`<idx_compare>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`print(`*`<idx_sim>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`as.data.frame(`*`<idx_sim>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`Ops(`*`<idx_index>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`Ops(`*`<idx_rate>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`c(`*`<idx_index>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  [`c(`*`<idx_rate>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/idx_methods.md)
  : Methods for objects of the idx\_ layer
- [`idx_panel()`](https://brassbe1982.github.io/AInferEcon/reference/idx_panel.md)
  : Build a model-by-period price panel from a price schedule
- [`idx_sim()`](https://brassbe1982.github.io/AInferEcon/reference/idx_sim.md)
  : Simulate a vintage-ladder price panel with known truth
- [`idx_task()`](https://brassbe1982.github.io/AInferEcon/reference/idx_task.md)
  : Price per successful task
- [`idx_truth()`](https://brassbe1982.github.io/AInferEcon/reference/idx_truth.md)
  : Known truth of the vintage-ladder simulator
- [`` `[`( ``*`<idx_panel>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/sub-.idx_panel.md)
  : Subsetting an idx_panel keeps its settings

## Token production and test-time compute (tpf\_)

- [`tpf_ces()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ces.md)
  : CES token production: output, shares and marginal products
- [`tpf_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_elasticity.md)
  : Own-price and cross elasticities of token demand (Hicks's general
  formula)
- [`tpf_fit()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_fit.md)
  : Estimate the CES token technology or the thinking logit
- [`tpf_sim()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_sim.md)
  : Simulate token-production or thinking-budget data with known truth
- [`tpf_truth()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_truth.md)
  : True values of a tpf_sim design
- [`tpf_ttc()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc.md)
  : Test-time compute: success probability and cost per success
- [`tpf_ttc_optimum()`](https://brassbe1982.github.io/AInferEcon/reference/tpf_ttc_optimum.md)
  : Cost-minimising thinking budget

## Agent task economics (agt\_)

- [`agt_batch_eff()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_eff.md)
  : Batching efficiency: one call for D subtasks against D separate
  calls
- [`agt_batch_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/agt_batch_threshold.md)
  : Batch widths: target efficiency, cost-minimising width and
  break-even
- [`agt_context_limit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_context_limit.md)
  : Context limits: widest batch and longest chain on one context
- [`agt_cost()`](https://brassbe1982.github.io/AInferEcon/reference/agt_cost.md)
  : Expected cost per success of delegating a task to an AI agent
- [`agt_frontier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_frontier.md)
  : Delegation frontier: the longest task an agent does more cheaply
  than a human
- [`agt_horizon_fit()`](https://brassbe1982.github.io/AInferEcon/reference/agt_horizon_fit.md)
  : Fit success curves on log human time (time horizon) or the horizon
  trend
- [`agt_log_summary()`](https://brassbe1982.github.io/AInferEcon/reference/agt_log_summary.md)
  : Summarise agent-session token counts (counts only)
- [`agt_multiplier()`](https://brassbe1982.github.io/AInferEcon/reference/agt_multiplier.md)
  : Agentic multiplier of a branching call tree
- [`agt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/agt_sim.md)
  : Simulate agent-task data with known truth
- [`agt_success()`](https://brassbe1982.github.io/AInferEcon/reference/agt_success.md)
  : Success curves of an AI agent on tasks of human duration t
- [`agt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/agt_truth.md)
  : True values of an agt_sim design
- [`print(`*`<agt_multiplier>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<agt_batch>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<agt_threshold>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<agt_context>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<agt_log>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<agt_success>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<agt_cost>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<agt_frontier>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<agt_horizon>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`summary(`*`<agt_horizon>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<summary.agt_horizon>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`coef(`*`<agt_horizon>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`vcov(`*`<agt_horizon>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  [`print(`*`<agt_sim>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/agt-methods.md)
  : Methods for agt\_ objects

## Token demand, copula two-part models (dem\_)

- [`dem_copula()`](https://brassbe1982.github.io/AInferEcon/reference/dem_copula.md)
  : A copula family bound to a parameter value
- [`dem_elasticity()`](https://brassbe1982.github.io/AInferEcon/reference/dem_elasticity.md)
  : Price elasticity of expected token demand and its two margins
- [`dem_icc()`](https://brassbe1982.github.io/AInferEcon/reference/dem_icc.md)
  : Intraclass correlations of token demand
- [`dem_mean()`](https://brassbe1982.github.io/AInferEcon/reference/dem_mean.md)
  : Expected token demand implied by a copula two-part fit
- [`dem_select()`](https://brassbe1982.github.io/AInferEcon/reference/dem_select.md)
  : Compare copula families by information criteria, LR and Vuong tests
- [`dem_sim()`](https://brassbe1982.github.io/AInferEcon/reference/dem_sim.md)
  : Simulate token demand from the copula two-part model
- [`dem_truth()`](https://brassbe1982.github.io/AInferEcon/reference/dem_truth.md)
  : Design truths of the copula two-part simulator
- [`dem_twopart()`](https://brassbe1982.github.io/AInferEcon/reference/dem_twopart.md)
  : Copula two-part model of token demand
- [`coef(`*`<dem_twopart>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md)
  [`vcov(`*`<dem_twopart>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md)
  [`logLik(`*`<dem_twopart>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md)
  [`nobs(`*`<dem_twopart>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md)
  [`summary(`*`<dem_twopart>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md)
  [`print(`*`<summary.dem_twopart>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md)
  [`print(`*`<dem_twopart>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md)
  [`predict(`*`<dem_twopart>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/dem-methods.md)
  : Methods for dem_twopart fits

## Rebound and Jevons decompositions (reb\_)

- [`reb_backfire()`](https://brassbe1982.github.io/AInferEcon/reference/reb_backfire.md)
  : One-sided tests of the backfire conditions of token demand
- [`reb_decompose()`](https://brassbe1982.github.io/AInferEcon/reference/reb_decompose.md)
  : Decomposition of token growth into demand, price, scope and
  efficiency terms
- [`reb_elasticities()`](https://brassbe1982.github.io/AInferEcon/reference/reb_elasticities.md)
  : Own-price, scope and efficiency elasticities of token demand
- [`reb_iv()`](https://brassbe1982.github.io/AInferEcon/reference/reb_iv.md)
  : Two-stage least squares with weak-instrument and rank diagnostics
- [`print(`*`<reb_fit>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`summary(`*`<reb_fit>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`print(`*`<summary.reb_fit>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`coef(`*`<reb_fit>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`vcov(`*`<reb_fit>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`nobs(`*`<reb_fit>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`print(`*`<reb_backfire>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`print(`*`<reb_decomposition>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`print(`*`<reb_utest>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`print(`*`<reb_twolines>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`print(`*`<reb_sim>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  [`print(`*`<reb_truth>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/reb_methods.md)
  : Methods for reb\_ objects
- [`reb_sim()`](https://brassbe1982.github.io/AInferEcon/reference/reb_sim.md)
  [`reb_truth()`](https://brassbe1982.github.io/AInferEcon/reference/reb_sim.md)
  : Simulate panels with known rebound and token-Kuznets truth
- [`reb_twolines()`](https://brassbe1982.github.io/AInferEcon/reference/reb_twolines.md)
  : Two-lines test of an inverted U (or U) with a split-sample break
  point
- [`reb_utest()`](https://brassbe1982.github.io/AInferEcon/reference/reb_utest.md)
  : Lind-Mehlum test of an inverted U (or U) with a Fieller interval for
  the extremum

## Market structure (mkt\_)

- [`mkt_conduct()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_conduct.md)
  : Estimate conduct and the fringe elasticity from observed margins
- [`mkt_cournot()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_cournot.md)
  : Symmetric Cournot benchmark (teaching only)
- [`mkt_dominant_fringe()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_dominant_fringe.md)
  : Dominant group with a competitive fringe (homogeneous good)
- [`mkt_hhi()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_hhi.md)
  : Herfindahl-Hirschman index with an explicit share basis
- [`mkt_lerner_ab()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_lerner_ab.md)
  : Lerner indices with conduct and a competitive fringe
- [`mkt_passthrough()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_passthrough.md)
  : Cost pass-through
- [`mkt_sim()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_sim.md)
  : Simulate a dominant group with a fringe (known conduct and fringe
  elasticity)
- [`mkt_truth()`](https://brassbe1982.github.io/AInferEcon/reference/mkt_truth.md)
  : Generating values, benchmark and claims of the market-structure
  layer

## Compute capacity and scarcity (cap\_)

- [`cap_capacity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_capacity.md)
  : Token capacity of a compute stock
- [`cap_fullprice()`](https://brassbe1982.github.io/AInferEcon/reference/cap_fullprice.md)
  [`print(`*`<cap_fullprice>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/cap_fullprice.md)
  : Full price and rationing by latency under rigid posted prices
- [`cap_latency()`](https://brassbe1982.github.io/AInferEcon/reference/cap_latency.md)
  : Delay function of utilisation
- [`cap_scarcity()`](https://brassbe1982.github.io/AInferEcon/reference/cap_scarcity.md)
  [`print(`*`<cap_scarcity>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/cap_scarcity.md)
  : Scarcity premium: log premium of the engine, or the linear benchmark
- [`cap_serving_cost()`](https://brassbe1982.github.io/AInferEcon/reference/cap_serving_cost.md)
  [`print(`*`<cap_serving_cost>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/cap_serving_cost.md)
  : Capacity cost of serving input and output tokens

## General equilibrium (ge\_)

- [`ge_band()`](https://brassbe1982.github.io/AInferEcon/reference/ge_band.md)
  : Mean and 5%/95% bands of a column by group
- [`ge_calibrate()`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md)
  [`print(`*`<ge_calibration_fit>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibrate.md)
  : Static calibration of the general equilibrium engine
- [`ge_calibration`](https://brassbe1982.github.io/AInferEcon/reference/ge_calibration.md)
  : Calibration inputs of the CompEcon general equilibrium engine
  (scenario)
- [`ge_cycle()`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md)
  [`print(`*`<ge_cycle>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/ge_cycle.md)
  : Investment cycle: one companion matrix for any build lag
- [`ge_mc()`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md)
  [`print(`*`<ge_mc>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/ge_mc.md)
  : Monte Carlo over paths of the token economy
- [`ge_params()`](https://brassbe1982.github.io/AInferEcon/reference/ge_params.md)
  : Model parameters of the general equilibrium engine
- [`ge_path()`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md)
  [`print(`*`<ge_path>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/ge_path.md)
  : Simulate one path of the token economy
- [`ge_providers()`](https://brassbe1982.github.io/AInferEcon/reference/ge_providers.md)
  : Provider table of the original engine's calibration scenario
- [`ge_solve()`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md)
  [`print(`*`<ge_eq>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/ge_solve.md)
  : Within-period equilibrium of the token market
- [`ge_sources()`](https://brassbe1982.github.io/AInferEcon/reference/ge_sources.md)
  : Calibration anchors of the original engine, with their grades
- [`ge_truth()`](https://brassbe1982.github.io/AInferEcon/reference/ge_truth.md)
  : The 47 manifest entries reproduced by the cap\_, ge\_ and mkt\_
  layers
- [`ge_welfare()`](https://brassbe1982.github.io/AInferEcon/reference/ge_welfare.md)
  : Welfare of an allocation of tokens
- [`summary(`*`<ge_mc>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)
  [`print(`*`<summary.ge_mc>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/summary.ge_mc.md)
  : Summary statistics of a GE Monte Carlo

## Token-augmented growth (gro\_)

- [`gro_bgp()`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
  [`print(`*`<gro_bgp>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_bgp.md)
  : Asymptotic balanced growth path and the explosion index Theta
- [`gro_compute_threshold()`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md)
  [`print(`*`<gro_threshold>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_compute_threshold.md)
  : Compute thresholds supported by the corrected ideas equation
- [`gro_divide()`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md)
  [`print(`*`<gro_divide>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_divide.md)
  : The Token Divide: output and wage gaps between two economies
- [`gro_ideas()`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md)
  [`print(`*`<gro_ideas>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_ideas.md)
  : Idea production with research hours and agent compute
- [`gro_labour_share()`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md)
  [`print(`*`<gro_labour>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_labour_share.md)
  : Labour share, wage and their responses to tokens
- [`gro_output()`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md)
  [`print(`*`<gro_output>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_output.md)
  : Output, factor shares and the corrected wage of the growth model
- [`gro_sim()`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md)
  [`print(`*`<gro_sim>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_sim.md)
  : Simulate data with known truth from the growth model
- [`gro_transition()`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md)
  [`print(`*`<gro_path>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md)
  [`summary(`*`<gro_path>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md)
  [`print(`*`<summary.gro_path>`*`)`](https://brassbe1982.github.io/AInferEcon/reference/gro_transition.md)
  : Transition path of the growth model by RK4 with an error check
- [`gro_truth()`](https://brassbe1982.github.io/AInferEcon/reference/gro_truth.md)
  : True values of the gro_sim designs

## Core (ie\_)

- [`ie_data_path()`](https://brassbe1982.github.io/AInferEcon/reference/ie_data_path.md)
  [`ie_demirer_path()`](https://brassbe1982.github.io/AInferEcon/reference/ie_data_path.md)
  : Locate local data that the package does not ship
- [`ie_notation()`](https://brassbe1982.github.io/AInferEcon/reference/ie_notation.md)
  : Notation used across AInferEcon
- [`ie_register_copula()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md)
  [`ie_copulas()`](https://brassbe1982.github.io/AInferEcon/reference/ie_register_copula.md)
  : Register a copula family for the dem\_ layer

## Datasets

- [`token_prices`](https://brassbe1982.github.io/AInferEcon/reference/token_prices.md)
  : Posted token prices of four model providers (snapshot of 2 Dec 2026)
- [`model_capability`](https://brassbe1982.github.io/AInferEcon/reference/model_capability.md)
  : Model capability: Epoch Capabilities Index with model metadata
- [`metr_horizon`](https://brassbe1982.github.io/AInferEcon/reference/metr_horizon.md)
  : METR 50% and 80% time horizons of AI models (Time Horizon 1.1)
- [`metr_tasks`](https://brassbe1982.github.io/AInferEcon/reference/metr_tasks.md)
  : METR task-level results of 23 agents (Time Horizon 1.1, trimmed)

## Package

- [`AInferEcon`](https://brassbe1982.github.io/AInferEcon/reference/AInferEcon-package.md)
  [`AInferEcon-package`](https://brassbe1982.github.io/AInferEcon/reference/AInferEcon-package.md)
  : AInferEcon: AI Inference Economics
