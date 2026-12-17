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

## What it does not show yet

- No block is undone on the devnet in this test; rollbacks are checked on generated chains.
- The follower starts from the origin of the chain every time; it does not resume, and a store that already holds blocks is refused.
- The size of the store, the time to build it and the time of an answer are not measured by this test.
- Nothing answers a request over a network yet: the store is read in process.
