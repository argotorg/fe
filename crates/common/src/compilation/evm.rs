use std::fmt;
use std::str::FromStr;

/// The Ethereum fork whose instruction set EVM code may use.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum EvmVersion {
    #[default]
    Osaka,
    Amsterdam,
    Bogota,
}

impl EvmVersion {
    pub const ALL: [Self; 3] = [Self::Osaka, Self::Amsterdam, Self::Bogota];

    /// The version `name` names, as `--evm-version` and the `evmVersion`
    /// metadata field spell it.
    pub fn parse(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|version| version.name() == name)
    }

    pub fn name(self) -> &'static str {
        match self {
            Self::Osaka => "osaka",
            Self::Amsterdam => "amsterdam",
            Self::Bogota => "bogota",
        }
    }
}

impl fmt::Display for EvmVersion {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

pub struct EvmProposal {
    pub number: u16,
    pub bogota_default: bool,
    /// Sonatina instruction names and their bytecode opcodes.
    pub instructions: &'static [(&'static str, u8)],
    pub additional_scope: Option<&'static str>,
}

/// The proposal choices for Bogota. Defaults precede optional proposals so a
/// conflict names the optional proposal first and suggests removing the default.
pub const EVM_PROPOSALS: &[EvmProposal] = &[
    EvmProposal {
        number: 8141,
        bogota_default: true,
        instructions: &[
            ("evm_tx_param", 0xb0),
            ("evm_frame_data_load", 0xb1),
            ("evm_frame_data_copy", 0xb2),
            ("evm_frame_param", 0xb3),
            ("evm_has_claim", 0xb4),
            ("evm_approve", 0xaa),
        ],
        additional_scope: None,
    },
    EvmProposal {
        number: 7851,
        bogota_default: true,
        instructions: &[("evm_set_self_delegate", 0xa7)],
        additional_scope: None,
    },
    EvmProposal {
        number: 8151,
        bogota_default: true,
        instructions: &[],
        additional_scope: Some("ECRECOVER rules"),
    },
    EvmProposal {
        number: 8483,
        bogota_default: true,
        instructions: &[],
        additional_scope: Some("Post-quantum registration system contracts"),
    },
    EvmProposal {
        number: 7906,
        bogota_default: false,
        instructions: &[("evm_tx_trace", 0xb6), ("evm_event_data_copy", 0xb7)],
        additional_scope: Some("ASSERT frames"),
    },
    EvmProposal {
        number: 8298,
        bogota_default: false,
        instructions: &[("evm_set_code_from", 0xa7)],
        additional_scope: None,
    },
    EvmProposal {
        number: 8250,
        bogota_default: false,
        instructions: &[],
        additional_scope: Some("Keyed nonces"),
    },
];

pub fn evm_instruction_mnemonic(ir_name: &str) -> String {
    ir_name
        .trim_start_matches("evm_")
        .replace('_', "")
        .to_ascii_uppercase()
}

impl EvmProposal {
    fn shared_opcode(&self, other: &Self) -> Option<u8> {
        self.instructions.iter().find_map(|&(_, opcode)| {
            other
                .instructions
                .iter()
                .any(|&(_, byte)| byte == opcode)
                .then_some(opcode)
        })
    }
}

/// The fork and effective proposal set for one compilation.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct EvmTarget {
    version: EvmVersion,
    // Bits correspond to entries in EVM_PROPOSALS.
    proposals: u8,
}

impl Default for EvmTarget {
    fn default() -> Self {
        Self::new(EvmVersion::default())
    }
}

impl EvmTarget {
    pub fn new(version: EvmVersion) -> Self {
        let mut target = Self {
            version,
            proposals: 0,
        };
        if version >= EvmVersion::Bogota {
            for (index, proposal) in EVM_PROPOSALS.iter().enumerate() {
                target.set(index, proposal.bogota_default);
            }
        }
        target
    }

    pub fn version(self) -> EvmVersion {
        self.version
    }

    /// Diagnoses disabled instructions and suggests a valid target for them.
    /// Sonatina handles the minimum-fork diagnostic on earlier bytecode targets.
    pub fn instruction_error(self, instruction: &str) -> Option<String> {
        if self.version < EvmVersion::Bogota {
            return None;
        }
        let (index, proposal) = EVM_PROPOSALS.iter().enumerate().find(|(_, proposal)| {
            proposal
                .instructions
                .iter()
                .any(|&(name, _)| name == instruction)
        })?;
        if self.has(index) {
            return None;
        }
        let mut suggested = self;
        for (other, enabled) in self.enabled() {
            if proposal.shared_opcode(enabled).is_some() {
                suggested.set(other, false);
            }
        }
        suggested.set(index, true);
        let mnemonic = evm_instruction_mnemonic(instruction);
        Some(format!(
            "{mnemonic} requires EIP-{}; use --evm-version {suggested}",
            proposal.number,
        ))
    }

    fn has(self, index: usize) -> bool {
        self.proposals & (1 << index) != 0
    }

    fn set(&mut self, index: usize, enabled: bool) {
        if enabled {
            self.proposals |= 1 << index;
        } else {
            self.proposals &= !(1 << index);
        }
    }

    fn enabled(self) -> impl Iterator<Item = (usize, &'static EvmProposal)> {
        EVM_PROPOSALS
            .iter()
            .enumerate()
            .filter(move |(index, _)| self.has(*index))
    }

    fn validate(self) -> Result<Self, String> {
        for (index, proposal) in self.enabled() {
            for (previous, other) in self.enabled().take_while(|(other, _)| *other < index) {
                if let Some(opcode) = proposal.shared_opcode(other) {
                    let mut suggested = self;
                    suggested.set(previous, false);
                    return Err(format!(
                        "EIP-{} and EIP-{} both define opcode {opcode:#04x}; write {suggested}",
                        proposal.number, other.number,
                    ));
                }
            }
        }
        Ok(self)
    }
}

impl FromStr for EvmTarget {
    type Err = String;

    fn from_str(value: &str) -> Result<Self, Self::Err> {
        let suffix_start = value.find(['+', '-']).unwrap_or(value.len());
        let (fork, mut suffix) = value.split_at(suffix_start);
        let version = EvmVersion::parse(fork).ok_or_else(|| {
            let names = EvmVersion::ALL.map(EvmVersion::name).join(", ");
            format!("unknown EVM fork `{fork}`; expected one of {names}")
        })?;
        if !suffix.is_empty() && version < EvmVersion::Bogota {
            return Err(format!(
                "proposal suffixes require `bogota`; write `{version}` without a suffix"
            ));
        }

        let mut target = Self::new(version);
        while !suffix.is_empty() {
            let (sign, rest) = suffix.split_at(1);
            let end = rest.find(['+', '-']).unwrap_or(rest.len());
            let (number, remaining) = rest.split_at(end);
            let index = number
                .parse::<u16>()
                .ok()
                .and_then(|number| EVM_PROPOSALS.iter().position(|proposal| proposal.number == number))
                .ok_or_else(|| {
                    let accepted = EVM_PROPOSALS
                        .iter()
                        .map(|proposal| proposal.number.to_string())
                        .collect::<Vec<_>>()
                        .join(", ");
                    format!("expected a proposal number after `{sign}`, got `{number}`; use one of {accepted}")
                })?;
            let add = sign == "+";
            if !add && !target.has(index) {
                return Err(format!(
                    "EIP-{} is already off; write {target} to leave it off",
                    EVM_PROPOSALS[index].number,
                ));
            }
            target.set(index, add);
            suffix = remaining;
        }
        target.validate()
    }
}

impl fmt::Display for EvmTarget {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.version.name())?;
        let default = Self::new(self.version);
        for (index, proposal) in default.enabled() {
            if !self.has(index) {
                write!(f, "-{}", proposal.number)?;
            }
        }
        for (index, proposal) in self.enabled() {
            if !default.has(index) {
                write!(f, "+{}", proposal.number)?;
            }
        }
        Ok(())
    }
}
