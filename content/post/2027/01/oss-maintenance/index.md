+++
title     = "Maintaining pgloader, pgcopydb and pg_auto_failover Without an Employer"
date      = "2027-01-12T15:00:00+0100"
draft     = true
tags      = ["PostgreSQL", "Open Source", "pgloader", "pgcopydb", "pg_auto_failover", "Funding"]
categories = ["PostgreSQL", "Projects"]
icon      = "🛠️"
+++

<!--
DRAFT, 2026-12-17. Numbers are from GitHub on 2026-12-16; refresh them the
day before publication (commands at the end of this comment).

OPEN DECISIONS, marked [DECISION] in the text:
  1. Share funding results or not (section "Quarterly releases").
  2. Say how one maintainer merged ~200 PRs in six months (AI-assisted
     maintenance), or leave it out. A candidate paragraph is in a comment
     at the end of "Since June".

PREREQUISITES before publication:
  - pgcopydb v0.19 is tagged, so the post links a release, not a branch;
  - release dates for pg_auto_failover and pgloader 4.0 are decided;
  - the Oracle campaign figures in the campaign shortcode call match
    yesql.fr data/campaigns/oracle-pgloader-v4.toml (raised, backers,
    updated).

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

All three were paid work when they started. Today none of them is, and
since June 2026 their repositories merged 198 pull requests, against 35 in
the seventeen months before. This article covers what changed in each
project, what comes next, and how the work is funded now that no employer
pays for it: quarterly releases, and one feature funded on its own, Oracle
support in pgloader.

<!--more-->
<!--toc-->

## Where these projects come from

pgloader started in 2005 as a Python script to load CSV files, and became a
Common Lisp program in 2013 that migrates whole databases from MySQL, SQL
Server and SQLite. Its larger features were paid for by the companies that
needed them: [Redpill Linpro](https://www.redpill-linpro.com/) sponsored the
SQL Server source for one of its customers' migrations, and it shipped to
every pgloader user. pg_auto_failover was written at Citus Data and
published in May 2019, a few months after Microsoft acquired the company.
pgcopydb started at Microsoft in December 2021, to move customer databases
between Postgres services faster than `pg_dump | pg_restore` can.

In each case an employer or a customer paid for the time, and the code was
published under an open source license because users and the company both
benefit when it is. When the employment ended, the license stayed and the
users stayed. The time to review pull requests, answer issues, test new
Postgres major versions and cut releases did not.

The effect is visible in the history. pgloader's last release is 3.6.10,
from November 2023. pg_auto_failover's last release is 2.2, from April 2025.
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

pgloader v4 is a rewrite in Clojure, merged to the main branch on June 21
([#1705](https://github.com/dimitri/pgloader/pull/1705)). It ships as one
JAR file that needs Java 21 and nothing else, and it reads the same `.load`
files and command line as v3. The source databases are reached through
their vendors' JDBC drivers (MySQL Connector/J, the Microsoft JDBC driver
for SQL Server, Xerial SQLite, pgJDBC), which replace the MySQL protocol
client and the FreeTDS bindings pgloader used to maintain itself.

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
  `wait_primary` when replication stalls
  ([#1149](https://github.com/hapostgres/pg_auto_failover/pull/1149));
- timeline-fork detection, which recovers a node left unusable by a failed
  switchover ([issue #683](https://github.com/hapostgres/pg_auto_failover/issues/683),
  fixed in [#1161](https://github.com/hapostgres/pg_auto_failover/pull/1161));
- logical replication slots that survive failover on Postgres 17 and later,
  through `synchronized_standby_slots`
  ([#1197](https://github.com/hapostgres/pg_auto_failover/pull/1197),
  [#1199](https://github.com/hapostgres/pg_auto_failover/pull/1199),
  [#1200](https://github.com/hapostgres/pg_auto_failover/pull/1200)), so a
  CDC consumer keeps its position when a standby is promoted;
- `pg_autoctl restart postgres`, a restart that goes through maintenance
  instead of racing the keeper
  ([#1198](https://github.com/hapostgres/pg_auto_failover/pull/1198));
- `ANALYZE` after promotion, so autovacuum starts from real statistics on
  the new primary
  ([#1206](https://github.com/hapostgres/pg_auto_failover/pull/1206)).

The monitor's state machine is now a declarative table
([#1185](https://github.com/hapostgres/pg_auto_failover/pull/1185)), and
`pg_autoctl inspect fsm mermaid` draws it
([#1164](https://github.com/hapostgres/pg_auto_failover/pull/1164)). The
test suite gained a step mode that runs one state transition at a time
([#1183](https://github.com/hapostgres/pg_auto_failover/pull/1183)), which
is how most of the fixes above were reproduced before being fixed.

### pgcopydb: CDC that survives cutover

v0.18 shipped in June with Postgres 17 and 18 support and a CDC engine
rewritten on SQLite. The 27 commits since then work on `pgcopydb follow`:

- DDL executed on the source is replicated through logical decoding as a
  typed message, so the target schema follows the source during a
  migration ([#1064](https://github.com/dimitri/pgcopydb/pull/1064));
- the SQLite spools are 300 times faster to read and commit, and apply
  latency went from 62 ms to 1 ms
  ([#1074](https://github.com/dimitri/pgcopydb/pull/1074));
- three fixes for losing the last transactions at cutover
  ([#1062](https://github.com/dimitri/pgcopydb/pull/1062),
  [#1069](https://github.com/dimitri/pgcopydb/pull/1069),
  [#1070](https://github.com/dimitri/pgcopydb/pull/1070)), and one for a
  v0.18 regression in the reported flush position
  ([#1077](https://github.com/dimitri/pgcopydb/pull/1077));
- `--enable-failover` creates the replication slot as a failover slot, and
  a failed sub-process restarts instead of stopping the migration
  ([#1073](https://github.com/dimitri/pgcopydb/pull/1073));
- rows with `REPLICA IDENTITY FULL` are located by primary key when one
  exists ([#1076](https://github.com/dimitri/pgcopydb/pull/1076)).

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

## Quarterly releases

The schedule I am willing to organize is one release per project per
quarter. Before each release, the open pull requests are triaged and either
merged, answered with the changes they need, or closed with the reason. The
release notes say what changed and which issues it closes, and packages
follow.

That schedule is a commitment of maintainer time every week of the year,
and it holds only when that time is funded. Two kinds of contracts get it
there:

- **A couple of partners.** A [partner](https://oss.theartofpostgresql.com/partner/)
  is a consultancy, a PostgreSQL vendor or a cloud provider whose customers
  run these tools. One partner contract stands for many deployments: the
  partner's support desk gets a direct path to upstream for its customers'
  problems, input on the roadmap, and a listing in the partner directory.
  The contracts are annual.
- **Many single sponsoring contracts.** A
  [member](https://yesql.fr/en/members/) is a company that runs one of the
  tools in its own production. Its contract covers its own issues and pull
  requests, which move ahead in the queue according to the tier. The
  contracts are monthly or annual, paid by card or on invoice with a
  purchase order.

The difference is who the contract speaks for: a partner for its customer
base, a member for its own systems. Either way, the projects stay under
their current licenses, and everything merged is public. Paying never buys
a private fork or a feature kept from other users: a fix funded by one
company ships to everyone in the next release.

Two one-off options sit next to the recurring contracts: a release sponsor
chooses which pull requests and features go into one release of one
project, and a fast lane pays for one blocking issue to be fixed in the
next release. The [members page](https://yesql.fr/en/members/) lists
all of them.

<!--
[DECISION 1] Results. Options:
  (a) one sentence with the number of paying organisations, no amounts;
  (b) nothing;
  (c) a short "where it stands" paragraph, e.g. "today the contracts fund
      N days a month, which covers releases for pgcopydb only".
(c) gives the reader the gap to close, which is what the section asks for.
-->

The broader question, how anyone funds an open source maintainer without
an employer in the loop, has more answers than these: GitHub Sponsors,
Open Collective, Tidelift, and grants such as the Sovereign Tech Agency's.
They are compared in
[Funding Open Source Without an Employer in the Loop](https://yesql.fr/en/funding-open-source/).
I first wrote about this in 2018, in
[Sustainable Open Source Development](/blog/2018/02/sustainable-open-source-development/).

## Oracle support in pgloader: funding one feature

pgloader still cannot migrate from Oracle. The request was opened in June
2015 ([issue #244](https://github.com/dimitri/pgloader/issues/244)) and is
still asked for in
[issue #1625](https://github.com/dimitri/pgloader/issues/1625), from
November 2024. In the 2018 article, I wrote that I didn't know anyone who
would hack Oracle support into pgloader on their own free time. That is
still true, so this feature gets its own funding, separate from the
maintenance contracts above.

pgloader v4 makes the work smaller than it used to be. Oracle publishes a
JDBC driver, and v4 already reaches MySQL, SQL Server and SQLite through
JDBC, so the Oracle source plugs into the same machinery. The
[campaign](https://yesql.fr/en/campaigns/oracle-pgloader-v4/) publishes
the scope:

- an Oracle source for pgloader v4, over JDBC;
- exact handling of `NUMBER`, `CLOB`, `BLOB` and `TIMESTAMP WITH TIME
  ZONE`;
- partitioned tables and materialized views;
- schema migration: constraints, indexes, sequences and comments;
- an integration test suite against Oracle 19c and 23ai;
- documentation for Oracle to Postgres migrations.

Porting PL/SQL code to PL/pgSQL is a different kind of work, and is left
out of this scope.

The campaign has a target that funds the whole scope, and a lower
threshold. Below the threshold, development does not start and pledges are
not charged. Above it, work starts and ships continuously in pgloader, under
the PostgreSQL license. Between the threshold and the target, the scope is
cut from the bottom of the list above, and the list of what will ship is
published before development starts. The amount raised so far is my own
investment, to scope the work before asking anyone else.

{{< campaign raised="7500" target="50000" threshold="30000" backers="1"
    updated="2026-09-03"
    url="https://yesql.fr/en/campaigns/oracle-pgloader-v4/"
    label="See the campaign and back it" >}}

This is how the SQL Server source was funded in its time, by one company.
A campaign lets several companies that need the same feature fund it
together, each for a part of the cost.

## What this changes for users

- Releases follow a quarterly schedule as soon as the funding allows it,
  starting with pgcopydb v0.19.
- Pull requests get a review. More than forty pull requests from outside
  contributors are open across the three projects, the oldest from 2020.
  They are triaged before each release.
- Issues that block production go first, whoever reports them. Contracts
  set the order among the rest.

If your company runs one of these tools in production, the
[roadmap](https://oss.theartofpostgresql.com/roadmap/) shows what is
planned, and the [partner](https://oss.theartofpostgresql.com/partner/) and
[members](https://yesql.fr/en/members/) pages show how to fund it. Questions
go to [dim@tapoueh.org](mailto:dim@tapoueh.org).
