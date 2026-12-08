# Great Invitations

This is a fork of MongooseIM shipping a fully functional, production ready port of ejabberd's `mod_invites`, an extension implementing a concept known as [Great Invitations](https://blog.prosody.im/great-invitations/).

In short it lets you create URIs to ease onboarding of users for your platform.

A guide on how to use this system from an enduser's perspective can be found at [https://joinjabber.org/tutorials/service/great_invitations/](https://joinjabber.org/tutorials/service/great_invitations/).

To configure MongooseIM is very similar to ejabberd, the major difference being the different file format (i.e. TOML). Here's what a basic configuration would look like:

```toml
...
[[listen.http]]
  port = 5280
  transport.num_acceptors = 10
  transport.max_connections = 1024

  [[listen.http.handlers.mod_invites_http]]
    host = "_"
    path = "/invites"

...
[modules.mod_invites]
  backend = "rdbms"
  access_create_account = "all"
  landing_page = "http://{{host}}:5280/invites/{{invite.token}}";
  site_name = "My MongooseIM Playground"
```

For an explanation of the various [configuration options](https://docs.ejabberd.im/admin/configuration/modules/#mod_invites) please be referred to ejabberd for the time being. The only difference being that `db_type` is `backend` instead on MongooseIM.

There are API commands available to create and list invites:

```shell
mongooseimctl invites generateInvite --host <domain>
```

to generate an invite, or

```shell
mongooseimctl invites listInvites --host <domain>
```

A full list of API commands can be obtained like this

```shell
mongooseimctl invites
```

Ad-hoc commands are available too, just like under ejabberd.

There's a [PR open](https://github.com/esl/MongooseIM/pull/4750), pending review, that hopefully will make this part of the official distribution, until then you're invited to give things a try with this fork here.

If there are questions, problems or you need custom modifications don't hesitate to contact me, either by email at stefan@strigler.de or use the [issue tracker](https://github.com/sstrigler/MongooseIM/issues).

This work was [kindly sponsored by NLnet](https://nlnet.nl/project/ejabberd-invites/) through their [NGI0 Commons Fund](https://nlnet.nl/commonsfund/). On this occasion a thousand times Thank You!


# MongooseIM platform

[![GitHub release](https://img.shields.io/github/release/esl/MongooseIM.svg)](https://github.com/esl/MongooseIM/releases)
[![CircleCI](https://dl.circleci.com/status-badge/img/gh/esl/MongooseIM/tree/rel-6.11.svg?style=shield)](https://app.circleci.com/pipelines/github/esl/MongooseIM?branch=rel-6.11)
[![Codecov](https://codecov.io/gh/esl/MongooseIM/branch/rel-6.11/graph/badge.svg)](https://app.codecov.io/gh/esl/MongooseIM/tree/rel-6.11)
[![GitHub Actions](https://github.com/esl/MongooseIM/actions/workflows/ci.yml/badge.svg?branch=rel-6.11)](https://github.com/esl/MongooseIM/actions/workflows/ci.yml?query=branch%3Arel-6.11)
[![Coveralls](https://coveralls.io/repos/github/esl/MongooseIM/badge.svg?branch=rel-6.11)](https://coveralls.io/github/esl/MongooseIM?branch=rel-6.11)

* [Getting started](https://esl.github.io/MongooseDocs/latest/getting-started/Installation/)
* [Developer's guide](https://esl.github.io/MongooseDocs/latest/developers-guide/Testing-MongooseIM/)
* [Packages](https://trymongoose.im/downloads#packages) / [Docker images](https://trymongoose.im/downloads#docker) / [Helm charts](https://trymongoose.im/downloads#helm)
* Product page: [https://www.erlang-solutions.com/products/mongooseim.html](https://www.erlang-solutions.com/products/mongooseim.html)
* Documentation: [https://esl.github.io/MongooseDocs/](https://esl.github.io/MongooseDocs/latest/)
* Try it now: [https://trymongoose.im](https://trymongoose.im)

## Get to know MongooseIM
MongooseIM is a robust, scalable and efficient XMPP server at the core of an Instant Messaging platform aimed at large installations.

<img align="left" src="doc/MongooseIM_logo.png" alt="MongooseIM platform's logo"/>

Designed for enterprise, it is fault-tolerant, can utilise the resources of multiple clustered machines, and easily scales for more capacity by simply adding a box or a VM.

MongooseIM can accept client sessions over vanilla XMPP, REST API and SSE, as well as Websockets, and BOSH (HTTP long-polling).

As a platform, MongooseIM includes several server-side (backend) and client-side (frontend) components.

We provide a test suite, metrics, a load testing platform, and a monitoring server.
We recommend third-party, open source client libraries for XMPP and REST API.

It is brought to you by [Erlang Solutions](https://www.erlang-solutions.com/).

**MongooseIM platform components**:

<img src="doc/MongooseIM_Platform_components.png" alt="MongooseIM platform schema" />

**Learn more:**

* Home: [http://github.com/esl/MongooseIM](http://github.com/esl/MongooseIM)
* Product page: [https://www.erlang-solutions.com/products/mongooseim.html](https://www.erlang-solutions.com/products/mongooseim.html)
* Documentation: [https://esl.github.io/MongooseDocs/](https://esl.github.io/MongooseDocs/)

## Download packages

For a quick start just download:

* The [Docker image](https://trymongoose.im/downloads#docker)
* The [Helm chart](https://trymongoose.im/downloads#helm)
* The [pre-built packages](https://trymongoose.im/downloads#packages) that suit your platform (Ubuntu, Debian, CentOS compatible: AlmaLinux and Rocky Linux)

## Public testing

Check out our test results:

* CI testing:
  * [GH Actions](https://github.com/esl/MongooseIM/actions?query=workflow%3ACI)
  * [CircleCI](https://app.circleci.com/pipelines/github/esl/MongooseIM)
* Code coverage:
  * [Codecov](https://codecov.io/gh/esl/MongooseIM) - reported by CircleCI.
  * [Coveralls](https://coveralls.io/github/esl/MongooseIM) - reported by GH Actions.

## Documentation

See the documentation for the latest releases:

* [Master](https://esl.github.io/MongooseDocs/latest/)
* [6.11.0](https://esl.github.io/MongooseDocs/6.11.0/)
* [6.10.0](https://esl.github.io/MongooseDocs/6.10.0/)
* [6.9.0](https://esl.github.io/MongooseDocs/6.9.0/)
* [6.8.1](https://esl.github.io/MongooseDocs/6.8.1/)
* [6.8.0](https://esl.github.io/MongooseDocs/6.8.0/)
* [6.7.0](https://esl.github.io/MongooseDocs/6.7.0/)
* [6.6.0](https://esl.github.io/MongooseDocs/6.6.0/)
* [6.5.0](https://esl.github.io/MongooseDocs/6.5.0/)
* [6.4.0](https://esl.github.io/MongooseDocs/6.4.0/)
* [6.3.3](https://esl.github.io/MongooseDocs/6.3.3/)
* [6.3.2](https://esl.github.io/MongooseDocs/6.3.2/)
* [6.3.1](https://esl.github.io/MongooseDocs/6.3.1/)
* [6.3.0](https://esl.github.io/MongooseDocs/6.3.0/)
* [6.2.1](https://esl.github.io/MongooseDocs/6.2.1/)
* [6.2.0](https://esl.github.io/MongooseDocs/6.2.0/)
* [6.1.0](https://esl.github.io/MongooseDocs/6.1.0/)
* [6.0.0](https://esl.github.io/MongooseDocs/6.0.0/)
* [5.1.0](https://esl.github.io/MongooseDocs/5.1.0/)
* [5.0.0](https://esl.github.io/MongooseDocs/5.0.0/)
* [4.2.0](https://esl.github.io/MongooseDocs/4.2.0/)
* [4.1.0](https://esl.github.io/MongooseDocs/4.1.0/)
* [4.0.1](https://esl.github.io/MongooseDocs/4.0.1/)
* [3.7.1](https://esl.github.io/MongooseDocs/3.7.1/)
* [3.6.2](https://esl.github.io/MongooseDocs/3.6.2/)
* [3.5.0](https://esl.github.io/MongooseDocs/3.5.0/)
* [3.4.1](https://esl.github.io/MongooseDocs/3.4.1/)
* [3.3.0](https://esl.github.io/MongooseDocs/3.3.0/)
* [3.2.0](https://esl.github.io/MongooseDocs/3.2.0/)
* [3.1.1](https://esl.github.io/MongooseDocs/3.1.1/)
* [3.0.1](https://esl.github.io/MongooseDocs/3.0.1/)

**MongooseIM documentation highlights:**

When developing new features/modules, please make sure you add basic documentation to the ['doc'](doc) directory, and add a link to your document in ['mkdocs.yml'](mkdocs.yml).

* [Tutorials](https://esl.github.io/MongooseDocs/latest/tutorials/How-to-build/). Learn how to:
    * [Build MongooseIM from source code](https://esl.github.io/MongooseDocs/latest/tutorials/How-to-build/)
    * [Set up MongoosePush](https://esl.github.io/MongooseDocs/latest/tutorials/push-notifications/Push-notifications/)
    * [Build an iOS messaging app](https://esl.github.io/MongooseDocs/latest/tutorials/iOS_tutorial/)
* [User Guide](https://esl.github.io/MongooseDocs/latest/user-guide/Features/). Learn all about how to use MongooseIM in your project. Explore its features, supported XEPs, RFCs and database backends, as well as its architecture and deployment strategies.
* [Configuration](https://esl.github.io/MongooseDocs/latest/configuration/configuration-files/). Explore available options including database backend configuration, access control lists, listener and extension modules.
* GraphQL API
  * [User API](https://esl.github.io/MongooseDocs/latest/graphql-api/User-GraphQL/) for development of client applications - see [schema documentation](https://esl.github.io/MongooseDocs/latest/graphql-api/user-graphql-doc.html).
  * [Admin API](https://esl.github.io/MongooseDocs/latest/graphql-api/Admin-GraphQL/) for managing MongooseIM node - see [schema documentation](https://esl.github.io/MongooseDocs/latest/graphql-api/admin-graphql-doc.html).
* [Operation and maintenance](https://esl.github.io/MongooseDocs/latest/operation-and-maintenance/Cluster-management-considerations/). See what to consider when building, monitoring, testing and distributing MongooseIM clusters.
* [Server developer's guide](https://esl.github.io/MongooseDocs/latest/developers-guide/Testing-MongooseIM/). Get all the information you need to expand the MongooseIM platform.

## Participate!

Suggestions, questions, thoughts? Contact us directly:

* Raise a [GitHub issue](https://github.com/esl/MongooseIM/issues)
* Email us at <a href='mailto:mongoose-im@erlang-solutions.com'>mongoose-im@erlang-solutions.com</a>
* Follow our [Twitter account](https://twitter.com/MongooseIM)
