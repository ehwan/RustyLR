//! Encode one or more verified certificates and check every Rust lookup.
//! Write the witness beside each certificate for independent Lean replay.
use caller_context::{Image, Source, Sparse};
use std::{env, fs, path::PathBuf};

#[derive(serde::Serialize)]
struct Evidence {
    #[serde(flatten)]
    image: Image,
    sparse: Sparse,
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    if env::args_os().len() < 2 {
        return Err("usage: caller-context CERTIFICATE.json ...".into());
    }
    println!(
        "certificate\tpositions\tstates\tblocks\tcontrol_B\tcontext_B\tdirectory_B\tsparse_B\tsparse_context_B"
    );
    for path in env::args_os().skip(1).map(PathBuf::from) {
        let source = Source::from_certificate(&fs::read(&path)?)?;
        let (control, image) = source.encode().map_err(|reason| {
            format!("{} requires the ordinary table ({reason})", path.display())
        })?;
        let (plain, sparse) = source.check(&control, &image);
        println!(
            "{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}",
            path.display(),
            source.positions(),
            source.states(),
            image.blocks(),
            control.bytes(),
            image.bytes(),
            image.directory_bytes(),
            plain.bytes(),
            sparse.bytes()
        );
        let file = path.with_extension("rows.json");
        fs::write(file, serde_json::to_vec(&Evidence { image, sparse })?)?;
    }
    Ok(())
}
