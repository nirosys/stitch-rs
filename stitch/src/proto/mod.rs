// Include generated protobuf code
include!(concat!(env!("OUT_DIR"), "/stitch.flow.rs"));

use prost::Message;
use crate::codegen::CodegenError;

impl FlowDag {
    pub fn encode_to_protobuf(&self) -> Result<Vec<u8>, CodegenError> {
        let mut buf = Vec::new();
        self.encode(&mut buf)?;
        Ok(buf)
    }
}
