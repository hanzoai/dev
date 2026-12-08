use dev_provider::fixture::{load_all, root};

#[test]
fn every_fixture_is_complete() {
    let all = load_all(&root()).unwrap_or_default();
    assert!(!all.is_empty(), "no fixtures under {}", root().display());
    // A fixture may lack events.json only if manifest.json lists it as unpinned.
    let manifest: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(root().join("manifest.json")).expect("manifest.json"),
    )
    .expect("manifest.json parses");
    let unpinned: Vec<&str> = manifest["unpinned_events"]
        .as_array()
        .expect("unpinned_events")
        .iter()
        .filter_map(|v| v.as_str())
        .collect();
    for f in all.iter().filter(|f| f.events.is_none()) {
        let id = format!("{}/{}", f.name, f.driver);
        assert!(
            unpinned.contains(&id.as_str()),
            "{id}: no events.json and not listed as unpinned"
        );
    }
    for id in &unpinned {
        assert!(
            all.iter()
                .any(|f| format!("{}/{}", f.name, f.driver) == *id),
            "manifest.json lists {id}, which is not a fixture"
        );
    }
    for f in &all {
        let id = format!("{}/{}", f.name, f.driver);
        let header = f
            .transcript
            .first()
            .and_then(|h| h.get("type"))
            .and_then(|t| t.as_str());
        assert_eq!(header, Some("transcript_start"), "{id}: header");
        assert!(f.transcript.len() > 1, "{id}: transcript has no entries");
        assert_eq!(f.input["driver"], f.driver.as_str(), "{id}: input driver");
        assert_eq!(f.input["fixture"], f.name.as_str(), "{id}: input fixture");
        if let Some(events) = &f.events {
            assert!(!events.is_empty(), "{id}: no events");
            assert!(
                events.iter().all(|e| e.get("type").is_some()),
                "{id}: untyped event"
            );
        }
    }
}
