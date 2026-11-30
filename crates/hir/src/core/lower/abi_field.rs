/// ABI field contexts that share field-type validation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AbiFieldContext {
    Event,
    Error,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AbiFieldDiagnosticKind {
    /// A tuple, or a type that is not a path.
    Unsupported,
    /// A fixed-size array, which cannot yet name its Solidity ABI type here.
    UnsupportedArray,
    /// A type without a Solidity type name for the signature.
    MissingSolCompat,
    /// A data field of an event whose type lacks an ABI trait that the
    /// event provider needs of it: `AbiSize`, `Encode<Sol>`, or both.
    MissingCodec { abi_size: bool, encode: bool },
    /// An `#[indexed]` field of an event whose type does not implement
    /// `TopicValue`, which the event provider calls to form its topic.
    MissingTopicValue,
}

/// Diagnostics for unsupported field types in ABI-bearing structs.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct AbiFieldDiagnostic {
    pub kind: AbiFieldDiagnosticKind,
    pub context: AbiFieldContext,
    pub ty: String,
    pub file: common::file::File,
    pub primary_range: parser::TextRange,
    pub struct_name: Option<String>,
    pub field_name: Option<String>,
}
