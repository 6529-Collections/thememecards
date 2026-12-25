# The Memes by 6529: card distributions

This repository records the wallets that were eligible to receive or mint each
Meme Card, and how those lists were made. It holds data and documents, not an app.

[The Memes](https://6529.io/the-memes) is a collection of NFT artworks. Each
artwork is a "card". Before a card mints, 6529 decides which wallets get one
for free and which can buy one early. The record of that decision goes here.

## Find a card

Each card has a folder named after its number. Card 591 is in
[`card591/`](card591). Cards 1, 2 and 3 share [`card1-3/`](card1-3).

Start with the PDF in the folder. It explains that card's distribution step by
step: the snapshot, the free airdrops, each minting phase and the public mint.

## Terms

| Term | Meaning |
| --- | --- |
| Address | A wallet on Ethereum. It starts with `0x`. |
| Airdrop | A card sent to a wallet for free, or to a subscriber who paid in advance. |
| Allowlist | The wallets that can mint in a phase, before the public mint. |
| Phase | A minting window. Phase 0 opens first, then Phase 1, then Phase 2. |
| Snapshot | A copy of who held which NFTs at one Ethereum block. |
| Subscription | A standing order to mint future cards from a prepaid balance. See [subscriptions](https://6529.io/about/subscriptions). |
| SZN | A season, which is a group of cards. |
| TDH | Total Days Held. It counts how long a wallet has held its cards. See the [definitions](https://6529.io/network/definitions). |
| Consolidation | Several wallets that belong to one person, counted together. |

## Files in a card folder

From card 221 on, folders use the same file names:

| File | What it holds |
| --- | --- |
| `*Meme_Card_<number>*.pdf` | The distribution, explained step by step |
| `airdrop_final.csv` | Wallets that get the card for free, such as the artist and the 6529 Museum |
| `phase_0_allowlists.csv` | Wallets that can mint in Phase 0 |
| `phase_0_airdrops.csv` | Subscribers who receive the card shortly before Phase 0 |
| `phase_1_*.csv`, `phase_2_*.csv` | The same two lists for Phases 1 and 2 |

Some folders have no airdrop file for one of the phases.

Each CSV row is a wallet address and a number of cards:

```csv
0x0220e0b5a23bf2419e643de74649a01bf77960ee,1
```

Cards 221 to 450 start each `phase_*` file with an `address,value` header row.
Cards 451 on have no header row. Allow for both if you read the files with code.

Before card 221, names vary. Common ones are:

| File | What it holds |
| --- | --- |
| `allow_*.csv`, `AL-*.csv`, `phase-*.csv` | One group on the allowlist, such as the artist's collectors |
| `allow_final.csv`, `allowfinal<number>_phase<n>.csv` | The full allowlist, or the full list for one phase |
| `airdrop_*.csv` | One group of airdrops, or the full list in `airdrop_final.csv` |
| `snapshot.csv`, or a block number such as `15356592.csv` | The snapshot the lists were made from |

## Check a random selection

Some lists include wallets picked at random. The PDF names an Ethereum block,
and that block's hash seeds the random number generator. Nobody can choose the
hash in advance, and anyone can look it up later.

What you can check in this repository depends on the card:

| Cards | What the folders hold |
| --- | --- |
| 4 to 151 | Most have the R script and the snapshot it reads |
| 152 to 356 | Most have the R script, but not the snapshot |
| 357 on | The PDF and the final lists, with no script or snapshot |

The script is `README.Rmd`. `README.md` is the same script with its output.

To repeat a selection from a folder that has both files:

1. Install [R](https://www.r-project.org/) and the `tidyverse`, `magrittr` and
   `rmarkdown` packages.
2. Open the folder's `README.Rmd`. Check that the path in the line starting
   `fn <-` matches the snapshot file in the folder.
3. Note the R and package versions in the "Versioning" section of the folder's
   `README.md`. The next step overwrites that file.
4. Run `rmarkdown::render("README.Rmd")` from that folder.
5. The script writes its lists over the CSV files in the folder. Run
   `git status --short .` to see the result. `M` marks a file that changed. `??`
   marks a new file.
6. If a CSV file changed, try again with the versions you noted. For a new CSV
   file, look for the same list under another name. In card 101, the script writes
   `allow_random1999memes_phase2.csv`, but the folder has
   `allow_random1000memes_phase2.csv`.

## Report a mistake

Post in the
[6529 Tech Feedback wave](https://6529.io/waves/e933d8d6-0c78-4e8f-aa12-f67d8c11b4dc)
with the card number and the file name.
