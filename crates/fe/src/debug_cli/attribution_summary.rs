use std::collections::BTreeMap;

use debug_export::{EthdebugAttribution, EthdebugEnvironment, InstructionClassification};

/// Human-readable diagnostics over the same model used for export, not a wire API.
pub(super) fn render(attribution: &EthdebugAttribution) -> String {
    let mut output = String::new();
    for program in &attribution.programs {
        let environment = match program.environment {
            EthdebugEnvironment::Create => "creation",
            EthdebugEnvironment::Call => "runtime",
        };
        let mut counts = [0usize; 4];
        let mut reasons = BTreeMap::<&str, usize>::new();
        let mut total = 0;
        for instruction in attribution
            .instruction_origin_index
            .iter()
            .filter(|instruction| instruction.code_object == program.id)
        {
            total += 1;
            let slot = match instruction.classification {
                InstructionClassification::SourceMapped => 0,
                InstructionClassification::Ambiguous => 1,
                InstructionClassification::Synthetic => 2,
                InstructionClassification::Unmapped => 3,
            };
            counts[slot] += 1;
            if instruction.classification == InstructionClassification::Unmapped {
                *reasons
                    .entry(
                        instruction
                            .classification_reason
                            .as_deref()
                            .unwrap_or("unspecified"),
                    )
                    .or_default() += 1;
            }
        }
        output.push_str(&format!(
            "\nAttribution: {} / {environment}\n",
            program.contract
        ));
        for (label, count) in [
            ("Unique exact source", counts[0]),
            ("Multiple candidate sources", counts[1]),
            ("Generated-code explanation", counts[2]),
            ("No source attribution", counts[3]),
            ("Total instructions", total),
        ] {
            output.push_str(&format!("  {label:<30} {count:>6}\n"));
        }
        if !reasons.is_empty() {
            output.push_str("  Why source attribution is missing:\n");
            for (reason, count) in reasons {
                output.push_str(&format!("    {reason}: {count}\n"));
            }
        }
    }
    output.push_str("\nAttribution is partial; these counts do not measure complete source coverage or transformation history.\n");
    output
}
