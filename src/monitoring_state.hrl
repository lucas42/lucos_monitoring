% Shared gen_server state records for monitoring_state_server, alerting,
% depends_on and status. Split out of monitoring_state_server.erl so all four
% modules can share the same record definitions without a circular include.

% Per-system state stored as a value in SystemMap.  Named fields prevent
% positional-tuple confusion and make it safe to add future fields without
% touching every read/write site.
-record(system_state, {
	host,
	system_type,
	source_checks_map = #{},
	normalised_cache  = #{},
	metrics           = #{},
	source_timestamps = #{},
	% The checks the last email said were failing (check id => check). See ADR-0005.
	emailed           = #{}
}).

% The system is deploying, until expiry_time.
-record(suppression_window, {
	expiry_time
}).

% The deploy has finished: nothing is decided until every source has reported,
% or the deadline passes.
-record(pending_verification, {
	sources,
	deadline = infinity
}).
