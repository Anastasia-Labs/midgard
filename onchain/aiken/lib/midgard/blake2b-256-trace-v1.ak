use midgard/blake2b_trace_v1.{Blake2bTraceControlV1}

pub type Blake2b256TraceControlV1 =
  Blake2bTraceControlV1

pub const version: Int = blake2b_trace_v1.version

pub const stage_ready: Int = blake2b_trace_v1.stage_ready

pub const stage_round: Int = blake2b_trace_v1.stage_round

pub const stage_terminal: Int = blake2b_trace_v1.stage_terminal

pub const block_bytes: Int = blake2b_trace_v1.block_bytes

const digest_bytes: Int = 32

pub fn control_is_well_formed(control: Blake2b256TraceControlV1) -> Bool {
  blake2b_trace_v1.control_is_well_formed(control, digest_bytes)
}

pub fn initial_control_v1(total_length: Int) -> Blake2b256TraceControlV1 {
  blake2b_trace_v1.initial_control_v1(total_length, digest_bytes)
}

pub fn encode_control_v1(control: Blake2b256TraceControlV1) -> ByteArray {
  blake2b_trace_v1.encode_control_v1(control, digest_bytes)
}

pub fn control_data_v1(control: Blake2b256TraceControlV1) -> Data {
  blake2b_trace_v1.control_data_v1(control)
}

pub fn control_from_data_v1(data: Data) -> Blake2b256TraceControlV1 {
  blake2b_trace_v1.control_from_data_v1(data, digest_bytes)
}

pub fn decode_control_v1(control_cbor: ByteArray) -> Blake2b256TraceControlV1 {
  blake2b_trace_v1.decode_control_v1(control_cbor, digest_bytes)
}

pub fn step_v1(
  control: Blake2b256TraceControlV1,
  block: Option<ByteArray>,
) -> Option<Blake2b256TraceControlV1> {
  blake2b_trace_v1.step_v1(control, block, digest_bytes)
}

pub fn digest_v1(control: Blake2b256TraceControlV1) -> Option<ByteArray> {
  blake2b_trace_v1.digest_v1(control, digest_bytes)
}
