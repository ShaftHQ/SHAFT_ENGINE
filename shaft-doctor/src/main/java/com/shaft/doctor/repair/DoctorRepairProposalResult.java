package com.shaft.doctor.repair;

import javax.annotation.Nullable;

/**
 * MCP-friendly result for deterministic or optional provider-assisted repair proposals.
 *
 * @param proposal isolated reviewed proposal, absent when provider generation failed safely
 * @param providerPatch optional provider patch status
 */
public record DoctorRepairProposalResult(
        @Nullable RepairProposal proposal,
        @Nullable DoctorRepairPatchResult providerPatch) {
}
