use simple_languages::backbone::render::pretty::Doc;

#[test]
fn pretty_doc_renders_without_panicking() {
    let doc = Doc::Text("hello world".to_string());
    assert!(!doc.render(80).is_empty());
    let nested = Doc::Text("let x = () in x".to_string()).nest(2);
    assert!(!nested.render(40).is_empty());
}
