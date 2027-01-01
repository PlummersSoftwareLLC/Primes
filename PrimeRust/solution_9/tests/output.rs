use std::process::Command;

#[test]
fn reports_own_label_and_other_algorithm() {
    for workers in ["1", "2"] {
        let result = Command::new(env!("CARGO_BIN_EXE_rob-p-batched-sieve"))
            .args(["--threads", workers, "--seconds", "0.001"])
            .output()
            .unwrap();
        let diagnostics = String::from_utf8(result.stderr).unwrap();
        assert!(result.status.success(), "{diagnostics}");
        assert!(diagnostics.contains("primes=78498,"));
        let stdout = String::from_utf8(result.stdout).unwrap();
        let fields: Vec<_> = stdout.trim().split(';').collect();
        assert_eq!(fields.len(), 5);
        assert_eq!(fields[0], "rob-p_rust_batched");
        assert!(fields[1].parse::<u64>().unwrap() > 0);
        assert!(fields[2].parse::<f64>().unwrap() >= 0.001);
        assert_eq!(fields[3], workers);
        assert_eq!(fields[4], "algorithm=other,faithful=yes,bits=1");
    }
}
