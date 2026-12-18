# The provider on a devnet

As a developer of the provider, I want to run it against a real node that I control, on my machine and in CI on every change, so that what the provider does with a chain can be shown on a chain that produces blocks within seconds instead of on a network that takes days to sync.

## What the test does

One command starts a cardano-node on a private devnet, follows its chain with the provider's follower into the provider's store, reads that store the way the provider answers a request, and then sends a payment through the node and finds it in the same store.

```text
  devnet genesis ──▶ cardano-node (socket) ──chain sync──▶ follower ──one transaction per block──▶ store
                          │                                                                          │
                          ├──local state query──▶ the node's tip ──┐        one read of the store ◀─┘
                          │                                        ▼        names a point, answers an address
                          │                                  must be equal   with proofs, finds a transaction
                          └──payment from the genesis key ──▶ the block that carries it, found by identifier
```

The node produces a block every tenth of a second. The test asks the node for its tip over local state query, a protocol the follower does not use, and reads the store before and after. It passes when one read of the store names the tip, its slot and its header hash, as the point of its last block, at a tip at least one hundred blocks long. That same read must also answer the address that holds the genesis funds from a built address tree: a root, at least one output, and a proof for every output that verifies against that root. It then requires the same again after the node has added twenty more blocks, so a follower that stops applying blocks fails it. A follower that cannot connect fails it too: a connection that fails or ends is raised, not ignored.

The second case spends the genesis output with the genesis key, in a transaction that pays a new address and returns the change, and submits it to the node. It passes when, in the store the follower writes, one read finds the transaction by its identifier as valid, in a block at or before the point the read names, and answers the paid output at the new address with a proof that verifies; a second read then answers the genesis address with only the change, again with a proof that verifies.

A node that cannot be started from the devnet genesis fails the first test case, before the follower is involved.

## How to run it

```text
just devnet
```

which runs `nix run --quiet .#devnet`: the same command the hosted job runs on every pull request. The command takes the node program and the genesis directory from the flake, so nothing needs to be installed or configured.

## Which harness it uses

The devnet comes from the `devnet` sublibrary of [cardano-node-clients](https://github.com/lambdasistemi/cardano-node-clients), at revision 8e16de5d7d14e142afc9085c2260a315612528d0, the revision pinned in `cabal.project`. It starts the node, patches the genesis start time and removes its run directory afterwards. The genesis files come from the same revision, and the node is cardano-node 11.0.1, the release that revision is built for. When the pin moves, this page must name the new revision: the documentation check fails otherwise.

## The store

The provider keeps everything it answers from in one database. It holds the set of unspent outputs, the address tree and the asset tree that the indexer [cardano-utxo-csmt](https://github.com/lambdasistemi/cardano-utxo-csmt) maintains, the rollback records, and the two columns of the transaction index. The follower writes each block into all of them in one transaction: a failure part way leaves every column as it was before the block. A followed block leaves one record, and one rollback undoes that block in every part. One step is outside that: the address tree is built by replaying the journal when the follower passes from restoring to following, and the replay is committed just before the first followed block. If that first block fails, the tree stays built while the tip stays at the last restored block; address reads are refused until a followed block is written, and a new follower refuses the store, which is rebuilt from the chain. The indexer's embedded store is used as it is; the provider adds its own columns to it and changes nothing in the indexer.

A new store starts from the outputs the genesis files create, which the follower seeds once, before the first block, from the files named in its configuration; a store that has already followed a block is not seeded again. The address tree is built when the follower leaves the restoring phase: until a block has been followed, an address is refused, not answered with an empty set. A store written by an earlier layout of this repository, with the transaction columns alone, is not migrated: it is rebuilt from the chain.

One read answers from one point. The point of the last block, the outputs at an address with their proofs and root, and the transactions asked for by identifier all come from one snapshot, so a block applied or a rollback made while the read is open changes none of its answer. Every proof is checked against the root of that snapshot before it is returned, and a proof verifies only for its address, its output reference, its output bytes and that root.

## The transaction index

The provider answers which block carries a transaction with one point lookup by transaction identifier. The index is two columns in the store. One holds, for each identifier, the block (its slot and header hash), the position in the block and whether the transaction was valid. The other holds the transaction exactly as the block carries it: a copy of the bytes in its own column, a provisional choice, because whether to keep a copy or to read the bytes back from the block is decided by the measurement of [issue 1](https://github.com/lambdasistemi/lockness-services/issues/1) and not here. Applying a block returns what undoes it, so a rollback removes exactly the transactions of that block, and a block without transactions returns an empty undo. A block the follower restores is indexed too and leaves no undo. A lookup that finds nothing says only that no applied block carries the identifier; a stored value that cannot be read is an error and never reads as not found. It is checked on generated chains with rollbacks and on real blocks from Byron to Conway, and the devnet test finds a payment through it.

## What the provider answers

As a terminal that reads a ledger through the seam, I want the provider to answer from its own store, to say what it cannot answer and why, and to give me what I need to check an answer without trusting it.

The provider is built over the store with `newBackend`, given the network it serves and a clock. It answers these requests:

| request | answer |
|---|---|
| outputs at an address | every output the address holds, each with its bytes and a proof, and the witness that holds those proofs |
| transactions by identifier | for each identifier asked, in the order asked: the transaction cut into its parts, or the answer that no applied block carries it. The answer states the archive tip the read was made at; it does not say which block carries a transaction |
| lineage of an output | the creating transaction cut into its parts, or the answer that no applied block carries it, stating the archive tip |
| profile, served network, held point | what the provider declares, the network it serves, and the point its store is at with the seconds since that point last moved |

A transaction is served only if the body of the stored bytes hashes to the identifier asked. When it does not, the request is refused as unavailable and the reason names the identifier.

Every other request, and every outputs query that is not an address, is refused as not covered; the refusal carries the name of the operation, which for an outputs query of any other kind is the name of the outputs operation. A request for another network is refused first, on every request, with the network asked and the network served. The network is the magic of the chain: the devnet test takes it from the genesis files of the node and the reader names the same one.

### One read, one point

An outputs read is one read of the store. The point, the outputs, the roots and the transactions that created the outputs all come from one snapshot, so what is answered was true together at one point.

- A read at the tip answers from the snapshot and states the point it was at. It is never refused for its point.
- A read at a named point is one read of the store, and it holds the store against commits from before its snapshot until it returns. A point that was the tip when the read began is therefore still the tip when it ends, and the read answers it. It is refused as an unavailable point, naming the point, when the tip was not that point when the read began. A write that leaves the tip where it was, such as a rollback that fails or a seed that is not taken, waits for the read like any other and does not refuse it.
- A terminal whose named point was refused asks again from the held point, not at the same point, which would be refused again. The devnet test reads the held point and asks again at it, up to fifty times.
- The profile, the served network and the held point state the point the store is at when it holds a block, and state the tip when it holds none.
- The seconds since the held point moved count from the last write that changed the tip: a block applied or a rollback that moved it. The point and its age are read while no commit runs, so they are of one moment.

A commit of the store, with the publication of its move, holds the store alone. It waits for the reads of a named point and of the held point that are open when it asks, and for no others: a read of a named point that comes after it waits behind it, and a read at the tip waits for nothing. Nothing is held across anything but a read or a write of the local store, and a read that is cancelled lets the commit go on. A commit therefore waits for at most the longest read open when it asks. The devnet test measures the time of those reads, not the commit itself: after the token walk it makes 100 reads of the held point, one after the other, while the node goes on adding a block every tenth of a second, and records each by its kind. In one run all 100 were answered, at 0.8 ms at the median and 1.0 ms at the longest, and none was refused; any outcome other than an answer or a refusal because the point was no longer the tip fails the test. This is one run on one machine: it shows the size of a read of this store, and it sets no limit.

### What is refused, and why

| refusal | when | what it carries |
|---|---|---|
| not covered | the request is not one the provider serves | the name of the operation |
| wrong network | the network asked is not the one served | the network asked and the network served |
| unavailable point | the point named is not the tip when the read began | the network and the point |
| unavailable | the store cannot be read, no block has been followed yet, the asset tree has no root, an output cannot be served as its block carries it, or stored bytes are not those of the transaction asked | a reason in words |

An output is served only as the block that created it carries it. The follower keeps an output in the form the ledger writes it, which differs from the form in the block when the block wrote a length in a longer form than needed. The provider compares the stored bytes of each output with the bytes of that output inside its creating transaction. When they differ, or when no transaction created the output (an output the genesis files created), the whole address is refused as unavailable and the reason names that output as `<transaction identifier in hex>#<index>`. No output is dropped from an answer and the stored bytes are never served in place of the block's. Closing this needs the follower to keep the bytes of the block; until then such an address is refused.

An address holding outputs while the asset tree has no root is refused as unavailable for want of the root the proofs need. An address that holds nothing is answered empty, with no witness, since it has nothing to prove.

### Checking an answer

Two functions check an outputs answer from the answer and its witness alone, without the store:

- `verifyOutputs` returns the address root the proofs compute, or nothing for an empty answer that has no witness. It shows the answer is consistent with itself.
- `verifyOutputsAgainst` takes a root accepted apart from the answer and refuses an answer whose computed root is not that root. It refuses an empty answer, which proves nothing.

Entries are checked in the order they are answered and the first that fails is named with its cause. Each entry must have a witness of the address kind, a partner root of 32 bytes equal to the partner root of the first entry, a proof that reads, and a proof whose steps each take at least one of the bits of its key that are still left after the jump of the root, no more than are left, and all of them together; a proof that fails this is refused as malformed. The jump must also be the start of the key, and a proof whose jump is not is refused as a key mismatch. The key must be the address followed by the output reference asked, and its value the leaf of the bytes answered. Each entry must also compute the same address root as the entries before it. A witness whose count differs from the entries, or that is missing, or present for an empty answer, is refused. The two trees have different roots, so the checker compares each across entries and never one with the other.

The check of the path matters: the tree library folds a proof over the key it carries, drops the jump of the root without comparing it and ignores bits no step takes, so a proof of one leaf could be written under another key. A proof is checked step by step against the bits left, before it is folded, so the library never reaches its error on a step that takes no bit or finds none left: such a proof is refused as malformed.

## The token walk

The last case of the devnet test mints a token and passes it through two more holders, then reads it back through the seam's reader over the provider. The reader asks the profile first, and the test names the node's network. It then reads the last holder's address at a held point and verifies every proof against a root taken apart from the answer, and walks from the last output back to the mint with transactions fetched from the provider alone. What is expected comes from what the test submitted: the three identifiers, the output each holder created and spent, and a quantity of one.

The test also changes the proof of the last holder one byte at a time, by adding one to the byte, and requires every change that reads as a different proof to be refused. A change that leaves the same proof, or that makes a proof that no longer reads, is not part of that claim: the second is refused as malformed and the first is not a change. The walk's requests are counted from the moment the walk starts, so a walk that took its transactions from somewhere else fails. After the walk the test makes a hundred reads of the held point while the node goes on adding blocks, records each as answered or refused because the point was no longer the tip, and prints the count, the median and the longest time of each kind; any other outcome fails it, and it requires that some were answered.

The time between blocks on the devnet is a tenth of a second. The provider declares one block in about twenty seconds as the time to the next move, which is the figure of the chain it serves, not of the devnet.

## What it does not show yet

- No block is undone on the devnet in this test; rollbacks are checked on generated chains.
- The follower starts from the origin of the chain every time; it does not resume, and a store that already holds blocks is refused.
- The size of the store and the time to build it are not measured by this test. The time of a read of the held point is, in one run of a hundred reads, and the time of a commit is not.
- Nothing answers a request over a network yet: the provider is called in process.
- The node never undoes a block here, so a rollback that retires a named point is shown only on generated chains. A forward move that leaves the named point can refuse a read on the devnet; a run need not show one, and the run measured here shows none.
- The store root a terminal accepts in the devnet test is the store's own, read once the path is served; it is a comparison on one machine, not a root taken from outside the store.
