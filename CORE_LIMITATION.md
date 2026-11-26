# Reference participation in the current SDK

The older ABI intersected the selected query axis with the neighbor table's
candidate `cell_id` column. When query and reference cells were disjoint, that
intersection was empty even though the table correctly identified the query in
`query_cell_id`. The collaborator branch addressed this with an explicit
`effective_cell_coverage: "reference_only"` declaration.

The current SDK already provides `participation: "reference"` for the ledger,
the reference space and the calibration model. Transfer selects the query
space, reads both spaces through bounded typed coordinate readers, and reads
the calibration through the self-linked contained-model reader. The model must
identify the supplied reference space, and the transfer checks ledger axes,
ranks, tie order and distances in those coordinates. Native ledger and
calibration references retain their producer linkage.
