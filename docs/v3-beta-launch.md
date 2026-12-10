# Gluon v3 on Ergo: Beta Launch

Gluon v3 is live on Ergo mainnet, as a beta. There are two reactors:

- **Gluon Dollar**, whose stablecoin, USDG, targets one US dollar:
  [dollar.ergo.gluon.stability.nexus](https://dollar.ergo.gluon.stability.nexus)
- **Gluon Gold**, whose stablecoin, GOLD3, targets one gram of gold:
  [gold.ergo.gluon.stability.nexus](https://gold.ergo.gluon.stability.nexus)

Both run the same contract. This post explains how Gluon v3 works, what changed since v2, where to find the code and
the security reports, and what risks you take by using it. Please read the last two sections before you put funds in.

---

## How Gluon v3 Works

[Gluon](https://eprint.iacr.org/2025/1372) is a cryptocurrency stabilization protocol. Each Gluon deployment is a
single on-chain box on Ergo, the **reactor**. The reactor holds a reserve of ERG and issues two tokens backed by it:

- **Neutrons** are the stablecoin. Their target price is the price of the pegged asset, as reported by an Ergo
  [oracle pool](https://github.com/ergoplatform/oracle-core): USDG for Gluon Dollar, GOLD3 for Gluon Gold.
- **Protons** are a claim on everything in the reserve that is not needed to back the neutrons: USDRS for Gluon
  Dollar, GRS for Gluon Gold. When the price of ERG rises, the reserve is worth more and protons gain more than ERG
  does; when it falls, protons absorb the loss. Protons are a leveraged position on ERG.

Anyone can interact with the reactor through four transactions:

| Transaction | You send | You receive |
|---|---|---|
| Fission | ERG | neutrons and protons, in proportion to their supplies |
| Fusion | neutrons and protons, in proportion to their supplies | ERG |
| Beta decay + | protons | neutrons |
| Beta decay − | neutrons | protons |

The state of a reactor is summarized by its **fusion ratio** `q`: the value of all neutrons in circulation at their
target price, divided by the reserve. It is the share of the reserve that backs the neutrons. In v3, neutrons are
valued at their full target price as long as `q` stays below 0.99, and protons are worth the rest of the reserve.

Gluon v3 keeps each reactor in a **healthy range**, `0.5 ≤ q ≤ 0.98`:

- Fission, fusion and beta decays are only allowed while the reactor is in the healthy range, and a beta decay must
  also leave it in that range.
- If the price of ERG moves the reactor out of the range, anyone may submit an **Adjust Peg** transaction. It changes
  the reactor's **peg factor** by 1 %. If `q` is above 0.98 (the reserve is thin), the target price of a neutron is
  lowered by 1 %. If `q` is below 0.5 (the reserve is ample), it is raised by 1 %. Adjust Peg can be repeated, one step
  per transaction, until the reactor is back in the healthy range.

This means the peg of a neutron is not fixed forever at exactly one dollar or one gram of gold. The target price is
`oracle price × peg factor`, and the peg factor starts at one dollar (or one gram) but can drift in 1 % steps when the
reserve becomes too thin or too ample. It also means that while a reactor is outside the healthy range, nobody can
fission, fuse or decay until someone adjusts the peg.

Every transaction pays fees, which mostly stay in the reserve and benefit proton holders: 0.1 % for fission, 0.5 % for
fusion, and for beta decays 0.5 % plus a term that grows with the net volume of beta decays in the same direction over
the last 14 days. On top of that, beta decays pay a 0.1 % fee to the oracle pool, and every transaction pays a dev fee
of up to 0.5 % to the treasury, which decreases as the total dev fees paid approach a cap fixed at deployment. The
contract also allows an optional 0.4 % fee for the interface that builds a transaction; the official frontends charge
none.

The prices come from the Ergo oracle pools: the USD pool for Gluon Dollar and the GoldPool for Gluon Gold. Every user
transaction must reference a recent oracle box (fewer than 35 blocks old).

---

## What Changed from v2 to v3

The biggest change is how v3 protects the peg. In v2, the price of a neutron was computed with a fusion ratio capped
at 0.66: as soon as the neutrons in circulation were worth more than 66 % of the reserve, every neutron started to
trade below its target price. In v3, neutrons keep their full target price up to a fusion ratio of 0.99, and the
reactor is kept below 0.98 by two mechanisms that v2 did not have: the healthy range, which blocks trading when the
reactor is too thin or too ample and stops beta decays from pushing it out of range, and Adjust Peg, which brings it
back by moving the peg 1 % at a time. In short, v2 let the stablecoin depreciate gradually and silently; v3 keeps it
at its target and, when that is no longer sustainable, moves the target explicitly, in small, visible steps.

v3 also generalizes the peg. v2 was written for gold only: it divided the oracle's price per kilogram of gold by 1000
to get the price of a gram. v3 multiplies the oracle price by a peg factor stored in the reactor, so the same contract
serves any oracle pool. This is what makes Gluon Dollar possible, alongside Gluon Gold.

Several smaller changes harden the contract. v3 checks the oracle box in all four user transactions, not only in beta
decays, so a forged price can no longer be used to slip past the healthy-range check. The slope of the volume-dependent
beta-decay fee is 1 instead of 0.5, which makes repeated beta decays in the same direction costlier. And the
transaction that changes the treasury key must now recreate the reactor under the same contract, which v2 did not
check.

Finally, v3 comes with new off-chain software. The transaction logic lives in a TypeScript SDK,
[`@stability-nexus/gluon-ergo-sdk`](https://www.npmjs.com/package/@stability-nexus/gluon-ergo-sdk), which the
contract's own tests exercise. The frontends are static sites: they have no backend and no secrets, read everything
directly from an Ergo node and the explorer in your browser, and charge no interface fee.

The v3 reactors are new reactors with new tokens. Neutrons and protons of v2 (GAU and GAUC) are not v3 tokens and are
not converted automatically: to move from v2 to v3, fuse or sell your v2 tokens and use the ERG in a v3 reactor.

---

## Gluon v2 Is Still Available

The v2 Gluon Gold reactor keeps running, and its frontend remains available at [gluon.gold](https://gluon.gold). We
will probably move that frontend to [gold-v2.ergo.gluon.stability.nexus](https://gold-v2.ergo.gluon.stability.nexus/)
soon.

Note that the v2 contract requires the oracle fee of a beta decay to go to a GoldPool buyback box whose identifying
token was burned in June 2026. Beta decays that owe an oracle fee therefore cannot be built on v2 anymore. Fission and
fusion are not affected.

---

## Fully Immutable and Autonomous

The Gluon v3 contracts are fully immutable and autonomous. No one operates them, and no one can update them:

- **There is no upgrade path.** The contract that guards each reactor is fixed in the reactor box. No key, no vote
  and no transaction can change its rules or replace it.
- **No one can move the reserve.** ERG leaves a reactor only through fusion and beta decays, at the prices the contract
  computes, and as the fees described above.
- **Every action is permissionless.** Fission, fusion, beta decays and Adjust Peg can be submitted by anyone, from any
  frontend or from their own code. Nobody needs to be online for the reactor to work.
- **The one privileged key is the treasury's,** and it can only do one thing: replace itself with another key. It
  decides where dev fees are paid. It cannot change the contract, the fees, the peg or the reserve.

The reactors do depend on the Ergo oracle pools for prices. If an oracle pool stopped publishing, its reactor could not
process any transaction until it resumed.

---

## Source Code

- **The contract:** [`contracts/Gluon.es`](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/main/contracts/Gluon.es),
  in [StabilityNexus/Gluon-Ergo-Contracts](https://github.com/StabilityNexus/Gluon-Ergo-Contracts). Both v3 reactors
  were compiled from commit
  [`bc0b9a0`](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/bc0b9a0334039adc068ec16819cde1abc01a61d0/contracts/Gluon.es).
  [Deployments.md](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/main/Deployments.md) lists each
  reactor's contract address, tokens and parameters, and `npm run verify` recompiles each recorded contract from its
  commit and checks that it matches the deployed one. The repository's tests execute every transaction type on a
  simulated chain.
- **The SDK:** [`sdk/`](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/tree/main/sdk) in the same
  repository, published as
  [`@stability-nexus/gluon-ergo-sdk`](https://www.npmjs.com/package/@stability-nexus/gluon-ergo-sdk).
- **The frontends:** the shared code is in
  [StabilityNexus/Gluon-Ergo-UI](https://github.com/StabilityNexus/Gluon-Ergo-UI). Each site is built from a fork
  that only adds its configuration:
  [StabilityNexus/Gluon-Ergo-UI-Dollar](https://github.com/StabilityNexus/Gluon-Ergo-UI-Dollar) for Gluon Dollar and
  [StabilityNexus/Gluon-Ergo-UI-Gold](https://github.com/StabilityNexus/Gluon-Ergo-UI-Gold) for Gluon Gold. The v2
  frontend is the `mainnet` branch of the shared repository.

---

## Security Reviews

The v3 contract was reviewed by AI agents (Claude Opus 5.5, running the security-review and security-remediation
skills in [`skills/`](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/tree/main/skills)). The reports are in
[`audits/`](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/tree/main/audits). They refer to the contract by
its former path, `GluonWBoxGuardScript.es`:

- [Security review of v3](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/main/audits/sec_review_2026-10-11T02-51-42Z_369fb81.md)
  and [its remediation report](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/main/audits/sec_review_2026-10-11T02-51-42Z_369fb81_remediations.md).
  The review found two medium-severity issues: beta decays could push a reactor out of the healthy range to force peg
  adjustments, and fission and fusion did not authenticate the oracle box. Both were fixed. The review also
  recommended rate-limiting Adjust Peg; that was not done, and Adjust Peg has no cooldown.
- [Audit of the October 2026 refactoring](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/main/audits/GluonWBoxGuardScript-refactoring-audit-2026-10.md),
  [review of its remediations](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/main/audits/GluonWBoxGuardScript-remediation-review-2026-10.md)
  and [audit of a later refactoring commit](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/main/audits/GluonWBoxGuardScript-refactoring-audit-bbc77a8.md).

These are AI reviews, not audits by a human security firm. The earlier
[human audit by Krasavice Blasen](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/main/audits/AuditReport-KB.pdf)
(November 2024) predates v3 and does not cover it. The contract also changed after the security review, before
deployment: the oracle price is no longer divided by 1000 (the peg factor now sets the unit), two type annotations were
adjusted for newer compilers, and several comments were rewritten. The reviews did not cover these changes, nor the SDK
or the frontends.

---

## Disclaimer and Call to the Community

**There is no guarantee that the contract, the SDK or the frontends are free of bugs.** This is a beta. A bug in the
contract cannot be fixed in place, because the contract is immutable: funds in a reactor are governed by the deployed
code, whatever it does. A bug in a frontend could build a transaction other than the one you intended. Nobody can
reverse a transaction or recover lost funds.

We ask the community to:

- **Inspect the contract and the frontends.** Read
  [`contracts/Gluon.es`](https://github.com/StabilityNexus/Gluon-Ergo-Contracts/blob/main/contracts/Gluon.es), check
  that the deployed reactors match it (`npm run verify`), and read the frontend code. Review your transactions in your
  wallet before signing them.
- **Do your own research.** Understand how the healthy range, Adjust Peg and the fees affect neutrons and protons
  before you hold either. Neutrons are not guaranteed to stay at one dollar or one gram of gold, and protons are a
  leveraged, volatile position on ERG.
- **Proceed with caution.** Start with small amounts that you can afford to lose.

If you find a vulnerability, please **do not open a public issue**. Contact the Stability Nexus team privately on
[Discord](https://discord.gg/YzDKeEfWtS) or [Telegram](https://t.me/StabilityNexus). For everything else, issues and
pull requests are welcome in the repositories above.
