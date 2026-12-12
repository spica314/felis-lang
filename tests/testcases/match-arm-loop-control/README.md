# Match arm loop control

The CPU fixture runs both runtime `Step` variants. Three selected `next` arms
write `x`, then the `stop` arm breaks with 2. Expected stdout is `xxx` and exit
status is 2. The match is the loop body tail; its arms terminate without dummy
values. PTX match lowering remains unsupported.
