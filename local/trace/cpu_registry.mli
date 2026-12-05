val ports : I8080_trace.Registry_check.ports
(** The ports of the [System] top, as the harness's waveform declares them, that
    [local/manifest.json] leaves unobserved. A change that adds, renames or removes a port changes
    this list or the manifest in the same commit; [make signals-check] compares both with a waveform. *)
