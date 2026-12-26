use {
    super::*,
    std::collections::{HashMap, HashSet},
};

#[test]
fn rope_names_match_the_wasm_vocabulary() {
    let module = EmissionModule::new();
    let raw = HashMap::new();
    let closures = HashMap::new();
    let tuples = HashMap::new();
    let exact = HashSet::new();
    let table = Table::new(&module, &raw, &closures, &tuples, &exact);
    let bytes = table.bytes_rope();
    let list = table.list_rope();

    assert_eq!(bytes.base.as_str(), "rope/bytes");
    assert_eq!(bytes.leaf.as_str(), "rope/bytes/leaf");
    assert_eq!(bytes.node.as_str(), "rope/bytes/node");
    assert_eq!(bytes.view.as_str(), "rope/bytes/view");
    assert_eq!(bytes.payload.as_str(), "bytes");

    assert_eq!(list.base.as_str(), "rope/list");
    assert_eq!(list.leaf.as_str(), "rope/list/leaf");
    assert_eq!(list.node.as_str(), "rope/list/node");
    assert_eq!(list.view.as_str(), "rope/list/view");
    assert_eq!(list.payload.as_str(), "elems");

    assert_eq!(table.bytes_force_func().as_str(), "bytes/force");
    assert_eq!(table.bytes_exact_func().as_str(), "bytes/exact");
    assert_eq!(table.bytes_embed_func().as_str(), "bytes/embed");
    assert_eq!(table.bytes_slice_func().as_str(), "bytes/slice");
    assert_eq!(table.bytes_read_func().as_str(), "bytes/read");
    assert_eq!(table.bytes_eql_func().as_str(), "bytes/eql");

    assert_eq!(table.list_force_func().as_str(), "list/force");
    assert_eq!(table.list_exact_func().as_str(), "list/exact");
    assert_eq!(table.list_embed_func().as_str(), "list/embed");
    assert_eq!(table.list_slice_func().as_str(), "list/slice");
    assert_eq!(table.list_read_func().as_str(), "list/read");
    assert_eq!(table.list_map_func().as_str(), "list/map");

    assert_eq!(table.list_bytes_force_func().as_str(), "list/bytes/force");
    assert_eq!(table.list_bytes_embed_func().as_str(), "list/bytes/embed");
}
