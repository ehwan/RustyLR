fn main() {
    println!("cargo::rerun-if-changed=src/readings.rustylr");
    let output = format!("{}/readings.rs", std::env::var("OUT_DIR").unwrap());
    rusty_lr::build::Builder::new()
        .file("src/readings.rustylr")
        .build(&output);
}
