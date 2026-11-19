//! Every `.hits` file the agent repo's hit_windows.py writes reads (`cargo test --release --test test_hits -- --ignored`, with
//! HITS_DIR set to its `.lab/partner/hurtfiles/cast_kit/hits`).
use training_mod_partner::hits::{How, Hits};

#[test]
#[ignore]
fn every_cast_hits_file_reads() {
    let dir = std::env::var("HITS_DIR").expect("HITS_DIR");
    let (mut files, mut hits, mut full) = (0, 0, 0);
    for e in std::fs::read_dir(&dir).unwrap() {
        let p = e.unwrap().path();
        if p.extension().map_or(true, |x| x != "hits") {
            continue;
        }
        let h = Hits::parse(&std::fs::read_to_string(&p).unwrap()).unwrap_or_else(|e| panic!("{}: {e}", p.display()));
        files += 1;
        hits += h.hits.len();
        full += h.hits.iter().filter(|n| n.how == How::Full).count();
        for n in &h.hits {
            for w in &n.windows {
                assert!(h.windows.iter().any(|x| x.aerial == n.aerial && x.index == *w), "{}: {:?}", p.display(), n);
            }
        }
    }
    println!("{files} files, {hits} named hits, {full} full");
    assert_eq!(files, 77);
}
