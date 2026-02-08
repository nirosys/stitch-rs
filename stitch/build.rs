fn main() {
    prost_build::compile_protos(&["src/proto/flow.proto"], &["src/proto/"]).unwrap();
}
