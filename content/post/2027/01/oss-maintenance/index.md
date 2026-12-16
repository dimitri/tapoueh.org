+++
title     = "Maintaining pgloader, pgcopydb and pg_auto_failover Without an Employer"
date      = "2027-01-12T15:00:00+0100"
draft     = true
tags      = ["PostgreSQL", "Open Source", "pgloader", "pgcopydb", "pg_auto_failover"]
categories = ["PostgreSQL", "Projects"]
icon      = "🛠️"
+++

<!--
DRAFT, 2026-12-16. Numbers are from GitHub on 2026-12-16; refresh them the
day before publication (commands at the end of this comment).

OPEN DECISIONS, marked [DECISION] in the text:
  1. Share funding results or not (section "How the work is funded").
  2. Say how one maintainer merged ~200 PRs in six months (AI-assisted
     maintenance), or leave it out. A candidate paragraph is in a comment
     at the end of "Since June".

PREREQUISITES before publication:
  - the roadmap page at oss.theartofpostgresql.com/roadmap/ is refreshed;
  - pgcopydb v0.19 is tagged, so the post links a release, not a branch;
  - release dates for pg_auto_failover and pgloader 4.0 are decided.

REFRESH:
  gh pr list -R <repo> --state merged --search "merged:2026-06-01..<date>" -L 500 --json number --jq length
  gh issue list -R <repo> --state closed --search "closed:2026-06-01..<date>" -L 1000 --json number --jq length
-->

pgloader, pgcopydb and pg_auto_failover move data into Postgres, copy it
between Postgres servers, and keep a Postgres service available through
failures. Azure Database for PostgreSQL runs its migration service on
pgcopydb, VMware Tanzu documents pg_auto_failover as its high availability
option, and pgloader has been migrating MySQL, SQL Server and SQLite
databases to Postgres since 2013.

All three started as somebody's job. Today none of them is, and since June
2026 their repositories merged 198 pull requests, against 35 in the
seventeen months before. This article covers what changed in each project,
what comes next, and how the work is funded now that no employer pays for
it.

<!--more-->
<!--toc-->

## Where these projects come from

pgloader started in 2005 as a Python script to load CSV files, and became a
Common Lisp program in 2013 that migrates whole databases from MySQL, SQL
Server and SQLite. pg_auto_failover was written at Citus Data and
published in May 2019, a few months after Microsoft acquired the company.
pgcopydb started at Microsoft in December 2021, to move customer databases
between Postgres services faster than `pg_dump | pg_restore` can.
<!-- [CHECK] pgloader's Python start year and which employer funded it. -->

In each case an employer paid for the time, and the code was published
under an open source license because users and the company both benefit
when it is. When the employment ended, the license stayed and the users
stayed. The time to review pull requests, answer issues, test new Postgres
major versions and cut releases did not.

The effect is visible in the history. pgloader's last release is 3.6.10, from
November 2023. pg_auto_failover's last release is 2.2, from April 2025.
pgcopydb went from August 2024 to June 2026 between v0.17 and v0.18.

## Since June

| Project          | PRs merged | Issues closed | Last release      | Unreleased on main |
|------------------|-----------:|--------------:|-------------------|--------------------|
| pgloader         |         57 |           408 | 3.6.10, Nov 2023  | v4, 3 months of fixes |
| pg_auto_failover |         61 |            26 | 2.2, Apr 2025     | 86 commits         |
| pgcopydb         |         80 |            65 | v0.18, Jun 2026   | 27 commits         |

Counts run from June 1 to December 16, 2026. Over the seventeen months
before, the same three repositories merged 1, 12 and 22 pull requests.

### pgloader: v4 on the JVM

pgloader v4 is a rewrite in Clojure, merged to the main branch on June 21.
It ships as one JAR file that needs Java 21 and nothing else, and it reads
the same `.load` files and command line as v3. The source databases are
reached through their vendors' JDBC drivers (MySQL Connector/J, the
Microsoft JDBC driver for SQL Server, Xerial SQLite, pgJDBC), which replace
the MySQL protocol client and the FreeTDS bindings pgloader used to
maintain itself.

The 408 closed issues come mostly from the triage that went with the
rewrite: every open issue was mapped to the change that fixes it in v4, or
closed when it described a Common Lisp runtime or packaging problem that no
longer exists. The mapping is
[in the repository](https://github.com/dimitri/pgloader/blob/main/clojure/GITHUB-ISSUES.md).

Since the merge, main has received fixes for SQL Server Azure AD
authentication, MySQL binary, UUID and inet columns, identifiers longer
than 63 characters, `.my.cnf` credentials, and SQLite views. A development
JAR is published from main at the
[v4-dev pre-release](https://github.com/dimitri/pgloader/releases/tag/v4-dev).

### pg_auto_failover: failover correctness

Most of the 86 commits since 2.2 fix situations where a cluster could end
up stuck or with two primaries:

- support for Postgres 17, 18 and 19;
- a split-brain fix for three data centers, where the monitor now assigns
  `wait_primary` when replication stalls (#1149);
- timeline-fork detection, which recovers a node left unusable by a failed
  switchover (#683, #1161);
- logical replication slots that survive failover on Postgres 17 and later,
  through `synchronized_standby_slots` (#1197, #1199, #1200), so a CDC
  consumer keeps its position when a standby is promoted;
- `pg_autoctl restart postgres`, a restart that goes through maintenance
  instead of racing the keeper (#1198);
- `ANALYZE` after promotion, so autovacuum starts from real statistics on
  the new primary (#1206).

The monitor's state machine is now a declarative table (#1185), and
`pg_autoctl inspect fsm mermaid` draws it. The test suite gained a step
mode that runs one state transition at a time, which is how most of the
fixes above were reproduced before being fixed.

### pgcopydb: CDC that survives cutover

v0.18 shipped in June with Postgres 17 and 18 support and a CDC engine
rewritten on SQLite. The 27 commits since then work on `pgcopydb follow`:

- DDL executed on the source is replicated through logical decoding as a
  typed message, so the target schema follows the source during a
  migration (#1064);
- the SQLite spools are 300 times faster to read and commit, and apply
  latency went from 62 ms to 1 ms (#1074);
- three fixes for losing the last transactions at cutover (#1062, #1069,
  #1070), and one for a v0.18 regression in the reported flush position
  (#1077);
- `--enable-failover` creates the replication slot as a failover slot, and
  a failed sub-process restarts instead of stopping the migration (#1073);
- rows with `REPLICA IDENTITY FULL` are located by primary key when one
  exists (#1076).

<!--
[DECISION 2] Candidate paragraph on how the work got done. Keep, rewrite
or drop:

One maintainer merging close to 200 pull requests in six months raises a
question, and the answer is that I work with an AI coding assistant. I
write the issue analysis and the plan, the assistant writes most of the
code and the tests, and I review every diff before it merges. The tests
matter more than before: each pg_auto_failover fix above comes with a
pgaftest scenario that reproduces the failure first, and each pgcopydb CDC
fix with a test in the CI matrix. Robert Haas wrote recently about LLMs
finding bugs faster than people can fix them [LINK]; on these three
projects, the same tools are what let one person close the gap.
-->

## What comes next

Releases come first. pgcopydb v0.19 is the closest, with the CDC work
above. pg_auto_failover 2.3 packages the 86 commits since 2.2. pgloader 4.0
replaces 3.6.10 once the open v4 pull requests are merged.
<!-- [ADJUST] dates per release, once decided. -->

After the releases, the largest piece of work is in pg_auto_failover:
**pg_walserver**, under review in
[#1193](https://github.com/hapostgres/pg_auto_failover/pull/1193), is a
server that speaks the Postgres replication protocol without a Postgres
instance behind it. It serves `pg_basebackup` and streaming standbys from
an archive directory. It is the first step towards disaster recovery in
pg_auto_failover: base backups and WAL archives managed by the monitor, and
a new region bootstrapped from archives instead of from a live standby.

The other items, with the issues they come from, are on the
[roadmap page](https://oss.theartofpostgresql.com/roadmap/):

- pg_auto_failover: several monitor nodes with consensus, a connection
  pooler node type, logical replication nodes, and major version upgrades;
- pgcopydb: a follow mode based on publications and subscriptions, finer
  filtering, and a built-in cutover command;
- pgloader: Oracle as a source, `ON CONFLICT DO NOTHING`, and writing the
  migration to a SQL file instead of applying it.

## How the work is funded

The projects stay under their current licenses, and everything merged is
public. What users can pay for is priority on the maintainer's time, in
tiers listed on the [pricing page](https://oss.theartofpostgresql.com/#pricing):

- **Community** use is free, with best-effort answers on GitHub;
- **monthly support tiers** put a company's issues and pull requests ahead
  in the queue, with a response time that depends on the tier;
- a **per-release sponsor** funds one quarterly release of one project and
  chooses which pull requests and features go into it;
- a **fast-lane** fee pays for one blocking issue to be fixed in the next
  release.

Paying never buys a private fork or a feature kept from other users. A fix
funded by one company ships to everyone in the next release.

The model replaces a single employer with many small contracts. It works if
the companies that depend on these tools in production treat them as a
supplier: a line in the budget sized to the risk of the tool stopping,
which for a migration service or a high availability setup is high.

<!--
[DECISION 1] Results. Options:
  (a) one sentence with the number of paying organisations, no amounts;
  (b) nothing, and the section stays as it is;
  (c) a short "what it covers so far" paragraph, e.g. "today the
      subscriptions cover N days a month of maintenance".
Without (a) or (c) the section reads as a description of a price list.
-->

## What this changes for users

- Releases follow a quarterly schedule, starting with pgcopydb v0.19.
- Pull requests get a review. More than forty pull requests from outside
  contributors are open across the three projects, the oldest from 2020.
  They are triaged before each release: merged, or answered with the
  changes they need, or closed with the reason.
- Issues that block production go first, whoever reports them. Paid tiers
  set the order among the rest.

If your company runs one of these tools in production, the
[roadmap](https://oss.theartofpostgresql.com/roadmap/) shows what is
planned and the [pricing page](https://oss.theartofpostgresql.com/#pricing)
shows how to move your issue up the list. Questions go to
[dim@tapoueh.org](mailto:dim@tapoueh.org).
