let length op = Rivet_i8080_ops.timings.(op land 0xff).Rivet_i8080_ops.length
let canonical ~origin raw = Result.to_option (Rivet_i8080_text.canonical ~origin raw)
