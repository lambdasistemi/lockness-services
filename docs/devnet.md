# The provider on a devnet

As a developer of the provider, I want to run it against a real node that I control, on my machine and in CI on every change, so that what the provider does with a chain can be shown on a chain that produces blocks within seconds instead of on a network that takes days to sync.

## What the test does

One command starts a cardano-node on a private devnet, follows its chain with the provider's follower, and checks that the follower catches up with the node.

```text
  devnet genesis ──▶ cardano-node (socket) ──chain sync──▶ follower ──▶ last applied point
                          │                                                     │
                          └──local state query──▶ the node's tip ──────────────┘ must be equal,
                                                                                 tip block number above 0
```

The node produces a block every tenth of a second. The test asks the node for its tip over local state query, a protocol the follower does not use, and reads the follower's last applied point before and after. It passes when the tip, its slot and its header hash, equals the follower's last applied point, at a tip at least one hundred blocks long. It then requires the same equality again after the node has added twenty more blocks, so a follower that stops applying blocks fails it. A follower that cannot connect fails it too: a connection that fails or ends is raised, not ignored.

A node that cannot be started from the devnet genesis fails the first test case, before the follower is involved.

## How to run it

```text
just devnet
```

which runs `nix run --quiet .#devnet`: the same command the hosted job runs on every pull request. The command takes the node program and the genesis directory from the flake, so nothing needs to be installed or configured.

## Which harness it uses

The devnet comes from the `devnet` sublibrary of [cardano-node-clients](https://github.com/lambdasistemi/cardano-node-clients), at revision 8e16de5d7d14e142afc9085c2260a315612528d0, the revision pinned in `cabal.project`. It starts the node, patches the genesis start time and removes its run directory afterwards. The genesis files come from the same revision, and the node is cardano-node 11.0.1, the release that revision is built for. When the pin moves, this page must name the new revision: the documentation check fails otherwise.

## The transaction index

The provider will answer which block carries a transaction with one point lookup by transaction identifier. The index is two columns that a caller adds to its own database. One holds, for each identifier, the block (its slot and header hash), the position in the block and whether the transaction was valid. The other holds the transaction exactly as the block carries it: a copy of the bytes in its own column, a provisional choice, because whether to keep a copy or to read the bytes back from the block is decided by the measurement of [issue 1](https://github.com/lambdasistemi/lockness-services/issues/1) and not here. Applying a block returns what undoes it, so a rollback removes exactly the transactions of that block, and a block without transactions returns an empty undo. A lookup that finds nothing says only that no applied block carries the identifier; a stored value that cannot be read is an error and never reads as not found. It is checked on generated chains with rollbacks and on real blocks from Byron to Conway; the follower does not feed it yet, so the devnet test does not exercise it.

## What it does not show yet

- The follower applies no block to storage; it only reports the last point it applied.
- The transaction index is not fed by the follower.
- No rollback happens on the devnet in this test.
- The follower starts from the origin of the chain every time; it does not resume.
