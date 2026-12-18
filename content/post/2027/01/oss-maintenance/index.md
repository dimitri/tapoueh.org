+++
title     = "Maintaining pgloader, pgcopydb and pg_auto_failover Without an Employer"
date      = "2026-12-22T15:00:00+0100"
draft     = true
tags      = ["PostgreSQL", "Open Source", "pgloader", "pgcopydb", "pg_auto_failover", "Funding"]
categories = ["PostgreSQL", "Projects"]
thumbnailImage = "/img/funded-maintenance.svg"
ogImage   = "og.png"
linkpreviews = true
+++

pgloader, pgcopydb and pg_auto_failover move data into Postgres, copy it
between Postgres servers, and keep a Postgres service available through
failures. Azure Database for PostgreSQL runs its migration service on
pgcopydb, VMware Tanzu documents pg_auto_failover as its high availability
option, and pgloader has been migrating MySQL, SQL Server and SQLite
databases to Postgres since 2013.

All three were paid work when they started. Today none of them is, and
the issue trackers show the difference: while the work was funded, 69% to
95% of the issues opened by outside contributors got a reply from a
maintainer within a week; in recent years, maintained best effort, 10% to
13% do.
Since June 2026 the three repositories merged 202 pull requests, against 35
in the seventeen months before. Here is what changed in each project, how
the work can be funded from now on, and the first feature put up for
funding on its own: Oracle support in pgloader, asked for since 2015.

<!--more-->
<!--toc-->

<!--
DRAFT. PUBLICATION: Tuesday 2026-12-22, 15:00 CET (decided 2026-12-18).
First of a series; the release posts carry the calls to action, in the
order the releases are ready (targets, never announced): pgcopydb v0.19
around Jan 12, pgloader v4 and the Oracle campaign around Jan 26,
pg_auto_failover 2.3 with pg_walserver around Feb 9.

Numbers are from GitHub on 2026-12-17, and agree with
the oss.theartofpostgresql.com pages and the Q4 report published that day.
Refresh them the day before publication (commands at the end of this
comment); the response-time table is copied from the oss home page.

DECIDED 2026-12-18: no funding results (this is the public launch of
the program); the "how ~200 PRs got merged" paragraph stays generic about
AI tools and names no vendor.

PREREQUISITES before publication (on 2026-12-21):
  - the link-preview data is refreshed, so GitHub badges are current:
    python3 -I tools/linkpreviews.py content/post/2027/01/oss-maintenance/index.md
  - the Oracle campaign figures in the campaign shortcode call match
    yesql.fr data/campaigns/oracle-pgloader-v4.toml (raised, backers,
    updated);
  - the monthly chart in "Since June" is refreshed (gh pr list, mergedAt
    bucketed by month);
  - the "172 waiting" figure matches the latest quarterly report;
  - the pgBackRest paragraph still matches pgbackrest.org/news.html.

This comment sits below the summary marker so the RSS feed (what Planet
PostgreSQL syndicates) never carries it; delete it before publishing.

REFRESH:
  gh pr list -R <repo> --state merged --search "merged:2026-06-01..<date>" -L 500 --json number --jq length
  gh issue list -R <repo> --state closed --search "closed:2026-06-01..<date>" -L 1000 --json number --jq length
  gh api repos/<repo>/compare/<last-tag>...main --jq .ahead_by
-->

## Where these projects come from

pgloader, pg_auto_failover and pgcopydb started in 2005, 2018 and 2021,
each inside a company that needed it, or that had a customer who did:
Dalibo, 2ndQuadrant, Citus Data and Microsoft. Their history is also a
history of who paid for the work, and of when that stopped. The timeline
runs from the first pgloader, in 2005, to today, with smaller tools and two
features of PostgreSQL itself along the way.

{{< timeline >}}
{{< milestone year="2005" title="pgloader in TCL" >}}
pgimport, a TCL tool by Jan Wieck, a PostgreSQL major contributor, is
imported as pgloader in March. I was on the board of Dalibo, and Dalibo's
customers paid for the work that followed. The whole history is still in
git, on the
[pgloader-v2 branch](https://github.com/dimitri/pgloader/commits/pgloader-v2/).
{{< /milestone >}}
{{< milestone year="2006" title="pgloader in Python" >}}
Version 2.0.2, in November, replaces the TCL code with Python, to load CSV
files into Postgres. The first ones came from Informix's `UNLOAD` command,
and Informix large objects were supported from the start.
{{< /milestone >}}
{{< milestone year="2008" title="prefix" >}}
[Prefix range matching](https://github.com/dimitri/prefix) for PostgreSQL,
the kind of lookup telephony call routing depends on, written for Hi-Media
and first committed in January, with Andrew Gierth's advice on the GiST
index. Packaging it as a module is how I got into building
`CREATE EXTENSION`.
{{< /milestone >}}
{{< milestone year="2009" title="preprepare" >}}
[A companion to pgbouncer](https://github.com/dimitri/preprepare), written
for another Hi-Media project: it prepares statements as soon as a server
connection opens, so that applications can call `EXECUTE` through a
connection pooler.
{{< /milestone >}}
{{< milestone year="2011" title="CREATE EXTENSION" >}}
Released in PostgreSQL 9.1, sponsored by Hi-Media and 2ndQuadrant. Every
extension since installs with one command, and pgextwlist and pginstall
build on it.
{{< /milestone >}}
{{< milestone year="2011" title="pgextwlist" >}}
Written for Heroku while I was at 2ndQuadrant, first committed in December:
an extension that lets a user who is not a superuser run `CREATE EXTENSION`
for a list of allowed extensions, so that a hosted Postgres service can
offer extensions without giving out superuser access.
{{< /milestone >}}
{{< milestone year="2013" title="pgloader in Common Lisp" >}}
For Galaxya, a customer of 2ndQuadrant France, the company I co-founded: its
migration away from MySQL has a downtime window the Python version is too
slow for. The goal becomes a whole MySQL database migrated to Postgres in a
single command, as told at the time in
[pgloader: what's next?](/blog/2013/01/pgloader-whats-next/).
{{< /milestone >}}
{{< milestone year="2013" title="Event triggers" >}}
Released in PostgreSQL 9.3, written on my own time, with 2ndQuadrant
France backing the work. pgcopydb's DDL replication starts
from an event trigger on the source.
{{< /milestone >}}
{{< milestone year="2014" title="pginstall" >}}
[The PostgreSQL Extension Installer](https://github.com/dimitri/pginstall),
made for Heroku and first committed in February. It works like
`apt install` for Postgres extensions, with your own managed repository and
federation between repositories: a build farm compiles extensions for each
platform, a repository server publishes them, and an installer fetches the
right binary archive at `CREATE EXTENSION` time. The prototype
has been quiet since 2016. Postgres has many more extensions today, and a
rewrite with modern tooling is the kind of work this initiative could bring
back.
{{< /milestone >}}
{{< milestone year="2014" title="pgloader: SQL Server" >}}
[Redpill Linpro](https://www.redpill-linpro.com/) sponsors the SQL Server
source for one of its customers' migrations, and it ships to every pgloader
user.
{{< /milestone >}}
{{< milestone year="2017" title="pgloader, best effort" >}}
pgloader has no funding of its own any more, and its maintenance moves to my
free time, as described in 2018 in
[Sustainable Open Source Development](/blog/2018/02/sustainable-open-source-development/).
{{< /milestone >}}
{{< milestone year="2018" title="citusha" >}}
pg_auto_failover starts at Citus Data, under the name citusha.
{{< /milestone >}}
{{< milestone year="2019" title="pg_auto_failover" >}}
Published as open source on May 2, under its new name, a few months after
Microsoft acquired Citus Data.
{{< /milestone >}}
{{< milestone year="2021" title="pgcopydb" >}}
Started at Microsoft in December, to move customer databases between
Postgres services faster than `pg_dump | pg_restore` can.
{{< /milestone >}}
{{< milestone year="2022–2024" title="The funding ends" >}}
Funded work stops on pg_auto_failover at the end of 2022, and on pgcopydb at
the end of 2024. Both stay in production where they were deployed, and
their users keep opening issues.
{{< /milestone >}}
{{< milestone year="2026" title="sqlfmt" >}}
A `gofmt`-style formatter for PostgreSQL SQL, first committed in August and
[introduced here](/blog/2026/08/introducing-sqlfmt-an-sql-gofmt-style-formatter/)
the same month.
{{< /milestone >}}
{{< milestone year="2026" title="Back on all three" >}}
pgloader v4, rewritten on the JVM, merges in June. By December the three
projects have merged 202 pull requests, and the funded maintenance program
opens.
{{< /milestone >}}
{{< /timeline >}}

In each case an employer or a customer paid for the time, and the code was
published under an open source license because users and the company both
benefit when it is. When the employment ended, the license stayed and the
users stayed. The time to review pull requests, answer issues, test new
Postgres major versions and cut releases did not.

The effect shows in two places. The first is releases: pgloader's last
release is 3.6.10, from November 2023, pg_auto_failover's is 2.2, from
April 2025, and pgcopydb went from August 2024 to June 2026 between v0.17
and v0.18. The second is how long outside contributors wait for an answer,
measured as the share of their issues and pull requests that got a first
reply from a maintainer within seven days:

{{< replychart >}}
pg_auto_failover | Funded, to end of 2022 | 69 | 76 | funded
                 | Best effort, since 2023 | 11 | 8  | unfunded
pgcopydb         | Funded, to end of 2024 | 76 | 86 | funded
                 | Best effort, since 2025 | 13 | 36 | unfunded
pgloader         | Funded, 2012–2016      | 95 | 97 | funded
                 | Best effort, 2017–2020 | 73 | 75 | mid
                 | Best effort, since 2021 | 10 | 26 | unfunded
{{< /replychart >}}

These rates were computed from the GitHub API on December 17, 2026. The
same figures are charted on the
[program's home page](https://oss.theartofpostgresql.com/#evidence), and
[the quarterly reports](https://oss.theartofpostgresql.com/letters/)
publish them every quarter.

## Since June

| Project          | PRs merged | Issues closed | Last release      | Unreleased on main |
|------------------|-----------:|--------------:|-------------------|--------------------|
| pgloader         |         58 |           408 | 3.6.10, Nov 2023  | v4, published as the v4-dev pre-release |
| pg_auto_failover |         63 |            26 | 2.2, Apr 2025     | 93 commits         |
| pgcopydb         |         81 |            65 | v0.18, Jun 2026   | 28 commits         |

Counts run from June 1 to December 17, 2026. Over the seventeen months
before, the same three repositories merged 1, 12 and 22 pull requests.
The quarterly reports start in July, so 108 of these pull requests, merged
in June with the pgloader v4 merge and the pgcopydb v0.18 release, are
not in them. The Q3 and Q4 reports list the other 94 one by one, except
three security policies merged after the Q4 report was published.

{{< monthbars series="pgloader, pg_auto_failover, pgcopydb"
    label="Pull requests merged per month, January 2025 to December 2026, per project"
    note="Pull requests merged per month, from GitHub. December 2026 runs to the 17th." >}}
2025-01 | 0 | 3 | 0
2025-02 | 0 | 3 | 4
2025-03 | 0 | 0 | 0
2025-04 | 0 | 5 | 2
2025-05 | 0 | 0 | 0
2025-06 | 1 | 0 | 0
2025-07 | 0 | 0 | 0
2025-08 | 0 | 0 | 0
2025-09 | 0 | 0 | 0
2025-10 | 0 | 0 | 0
2025-11 | 0 | 1 | 0
2025-12 | 0 | 0 | 0
2026-01 | 0 | 0 | 0
2026-02 | 0 | 0 | 0
2026-03 | 0 | 0 | 0
2026-04 | 0 | 0 | 0
2026-05 | 0 | 0 | 16
2026-06 | 49 | 0 | 59
2026-07 | 7 | 47 | 2
2026-08 | 0 | 3 | 0
2026-09 | 1 | 3 | 0
2026-10 | 0 | 5 | 17
2026-11 | 0 | 0 | 2
2026-12 | 1 | 5 | 1
{{< /monthbars >}}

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

Besides support for Postgres 17, 18 and 19, the commits since 2.2 make
failover safer, starting with situations where a cluster could end up stuck
or with two primaries:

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

{{< image src="fig-failover-slot.svg" title="A failover-safe logical slot, driven by pg_auto_failover's existing orchestration." >}}

The monitor's state machine is now a declarative table
([#1185](https://github.com/hapostgres/pg_auto_failover/pull/1185)), and
`pg_autoctl inspect fsm mermaid` draws it
([#1164](https://github.com/hapostgres/pg_auto_failover/pull/1164)). The
test suite gained a step mode that runs one state transition at a time
([#1183](https://github.com/hapostgres/pg_auto_failover/pull/1183)), which
is how most of the fixes above were reproduced before being fixed.

### pgcopydb: CDC that survives cutover

v0.18 shipped in June with Postgres 17 and 18 support and a CDC engine
rewritten on SQLite. Most of the commits since then work on `pgcopydb follow`:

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

{{< image src="fig-pgcopydb-message.svg" title="pgcopydb replicates DDL as a logical decoding message, not through a queue table." >}}

Merging about 200 pull requests in six months comes from four things working together. A process: every change starts
from a written analysis of the issue and a plan, and lands with a test that
reproduces the problem. A CI that can be trusted: the pg_auto_failover
suite replays failover scenarios one transition at a time, and the pgcopydb
CDC tests run against the three logical decoding plugins. Knowledge of the
code bases, which I wrote, so that a plan starts from the right place and a
review knows where to look. And AI coding assistance for much of the
writing, with every diff reviewed before it merges.

## What comes next

Releases come first. pgcopydb v0.19 is the closest, with the CDC work
above. pg_auto_failover 2.3 packages the commits since 2.2. pgloader 4.0
is the next planned release, after the open v4 pull requests.

After the releases, the largest piece of work is in pg_auto_failover:
**pg_walserver**, under review in
[#1193](https://github.com/hapostgres/pg_auto_failover/pull/1193), is a
server that speaks the Postgres replication protocol without a Postgres
instance behind it. It serves `pg_basebackup` and streaming standbys from
an archive directory. It is the first step towards disaster recovery in
pg_auto_failover: base backups and WAL archives managed by the monitor, and
a new region bootstrapped from archives instead of from a live standby. The
archiving design is drafted in
[#1186](https://github.com/hapostgres/pg_auto_failover/pull/1186):

{{< image src="fig-walserver-dr.svg" title="The archiver receives the primary's WAL and keeps base backups; pg_walserver serves both to a standby in a new region. Design under review in #1186 and #1193." >}}

The other items, with the issues they come from, are on the
[roadmap page](https://oss.theartofpostgresql.com/roadmap/):

- pg_auto_failover: several monitor nodes with consensus, a connection
  pooler node type, logical replication nodes, and major version upgrades;
- pgcopydb: a follow mode based on publications and subscriptions, finer
  filtering, and a built-in cutover command;
- pgloader: Oracle as a source, `ON CONFLICT DO NOTHING`, and writing the
  migration to a SQL file instead of applying it.

## How the maintenance is funded

pgBackRest went through the same situation this year, in public. After
Crunchy Data was sold, its maintainer, David Steele, kept the project going
while looking for a position or for sponsors to fund the work, and on April
27, 2026 he
[announced](https://pgbackrest.org/news.html#no-longer-maintained) that
pgBackRest was no longer maintained. Three weeks later the project
[continued](https://pgbackrest.org/news.html#will-continue), funded by a
coalition of sponsors, so that a single acquisition no longer decides
whether the work happens. The sponsors are companies that rely on
pgBackRest for their own products and customers, and every release since
then names them.

The same idea funds pgloader, pgcopydb, pg_auto_failover and a fourth
tool, pgextwlist. Christoph Berg, now at CYBERTEC, has maintained
pgextwlist for years, up to its 1.20 release in July: thank you, Christoph. For pgextwlist, the funding
is what lets me come back and help with the project. Two kinds of contracts
make up the funding:

- **A couple of partners.** A [partner](https://oss.theartofpostgresql.com/partner/)
  is a consultancy, a PostgreSQL vendor or a cloud provider that ships,
  hosts or supports these tools for its customers. One partner contract
  stands for many deployments. Depending on the tier, it brings a written
  first assessment of the partner's issues within 5 business days, which
  is a target, input on the roadmap, and a listing in the partner
  directory. The contracts are annual.
- **Many single sponsoring contracts.** A
  [member](https://yesql.fr/en/members/) is a company that runs one of the
  tools in its own production. Depending on the tier, it gets an earlier
  look at its issues, with a written first assessment within 5 business
  days, also a target, and a say in the roadmap. The contracts are
  monthly or annual.

The difference is who the contract speaks for: a partner for its customer
base, a member for its own systems. Either way, the projects stay under
their current licenses, and everything merged is public. Paying never buys
a private fork or a feature kept from other users: a fix funded by one
company is published for everyone.

Releases target a quarterly cadence; funding is what makes each cycle
happen. A cycle starts with triage: open pull requests are merged, answered
with the changes they need, or closed with a reason, and the release notes
list what changed and which issues it closes.
[How Funded Maintenance Works](https://oss.theartofpostgresql.com/how-it-works/)
describes the order of work, how releases follow PostgreSQL major versions,
and what funding does not buy, and the quarterly reports account for each
quarter, including a cycle that did not happen. One-off contracts fund a
single release cycle or a single blocking issue; the
[members page](https://yesql.fr/en/members/) lists them.

The broader question, how anyone funds an open source maintainer without
an employer in the loop, has more answers than these: GitHub Sponsors,
Open Collective, Tidelift, and grants such as the Sovereign Tech Agency's.
They are compared in
[Funding Open Source Without an Employer in the Loop](https://yesql.fr/en/funding-open-source/).
I first wrote about this in 2018, in
[Sustainable Open Source Development](/blog/2018/02/sustainable-open-source-development/).

## Oracle support in pgloader: funding one feature

The first request for an Oracle source in pgloader dates from June 2015
([issue #244](https://github.com/dimitri/pgloader/issues/244)), and the
latest from November 2024
([issue #1625](https://github.com/dimitri/pgloader/issues/1625)). In the 2018 article, I wrote that I didn't know anyone who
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
out of this scope. Translating code from one language to another is a
compiler's job: the PL/SQL source is parsed into an intermediate
representation, and PL/pgSQL is generated from it, with Oracle packages,
package variables and `OUT` parameters each needing a translation of their
own. I started that work in 2015 with
[plconvert](https://github.com/dimitri/plconvert), a PL/SQL parser and
converter written in Common Lisp, dormant since 2018. The campaign page
says PL/SQL porting gets its own campaign if there is demand for it, and
that campaign would start by porting plconvert to Clojure, next to pgloader
v4.

The campaign has a target that funds the whole scope, and a lower
threshold. Below the threshold, development does not start and pledges are
not charged. Above it, work starts and ships continuously in pgloader, under
the PostgreSQL license. Between the threshold and the target, the scope is
cut from the bottom of the list above, and the list of what will ship is
published before development starts. The amount raised so far is my own
investment, to scope the work before asking anyone else, and I am still
its only backer: until this article, the campaign was not announced
anywhere. This is where the asking starts.

{{< campaign raised="7500" target="50000" threshold="30000" backers="1"
    updated="2026-12-17"
    url="https://yesql.fr/en/campaigns/oracle-pgloader-v4/"
    label="See the campaign and back it" >}}

This is how the SQL Server source was funded in its time, by one company.
A campaign lets several companies that need the same feature fund it
together, each for a part of the cost.

## What users can expect from here

Whether or not your company funds the work, you run the same releases, file
issues in the same public trackers, and read the same quarterly reports.
What changes from here is how the maintenance work is organized, and these
practices apply to everyone, funded or not:

- Releases target a quarterly cadence, starting with pgcopydb v0.19;
  funding is what makes each cycle happen.
- Security reports and data-loss bugs go first, for everyone, whatever the
  funding. Funded tiers get an earlier look at their issues; everyone else
  is handled in the public queue, best effort.
- A setup that used to work and stops working, with a new PostgreSQL major
  version or a new operating system, is looked at whether its project is
  funded or not. The quarterly reports show which projects were worked on.
- Outside contributions are triaged before each release. On December 17,
  172 issues and pull requests from outside contributors were waiting for
  a first reply across the three projects, as the
  [Q4 report's backlog table](https://oss.theartofpostgresql.com/letters/2026-q4/#everything-that-closed)
  shows.
- pgloader, pgcopydb and pg_auto_failover publish a security policy with
  private vulnerability reporting. Only the current release and the
  development branch are supported: fixes, security fixes included, land
  there.

The AI coding tools mentioned above are a maintenance cost, like CI
runners and test machines. What funding pays for is the part a tool does
not do: reproducing an issue reported from production, deciding what a
project does and does not do, reviewing every change, handling security
reports, and answering for each release. The rules for
AI-assisted contributions are in
[Funded Maintenance in the Age of AI](https://oss.theartofpostgresql.com/ai/).

If your company runs one of these tools in production, the
[roadmap](https://oss.theartofpostgresql.com/roadmap/) shows what is
planned, and the [partner](https://oss.theartofpostgresql.com/partner/) and
[members](https://yesql.fr/en/members/) pages explain how to take part.
Questions go to [dim@tapoueh.org](mailto:dim@tapoueh.org).

The next articles here follow each project as its release ships, starting
with pgcopydb v0.19, then pgloader v4 and pg_auto_failover with
pg_walserver. The [RSS feed](/index.xml) and the newsletter below are the
ways to follow along.
