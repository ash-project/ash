<!--
SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>

SPDX-License-Identifier: MIT
-->

# Working with AI

This guide is about using AI coding agents, like Claude Code, Codex or Cursor, to work on an Ash application. For building AI features into your application, see [Ash AI](https://hexdocs.pm/ash_ai).

## Usage Rules

Ash and many of its extensions ship a `usage-rules.md` file in their hex packages: guidance for agents, written by the package maintainers. Because the rules come from your `deps` folder, they match the versions you have installed.

The [`usage_rules`](https://hexdocs.pm/usage_rules) package collects those rules from your dependencies, and writes them to your agent's instructions file (`AGENTS.md`, `CLAUDE.md`, etc.) or turns them into [agent skills](https://agentskills.io).

### Installation

```sh
mix igniter.install usage_rules
```

### Configuration

Usage rules are configured in your `mix.exs`. We suggest putting the Ash rules in a skill, so that your agent loads them when they are relevant instead of having them in context all of the time:

```elixir
def project do
  [
    # ...
    usage_rules: usage_rules()
  ]
end

defp usage_rules do
  [
    # The file your agent reads its instructions from
    file: "AGENTS.md",
    # Rules to include directly in that file. These cover
    # looking up documentation, along with Elixir and OTP basics.
    usage_rules: ["usage_rules:all"],
    skills: [
      # Where your agent looks for skills
      location: ".claude/skills",
      build: [
        "ash-framework": [
          description:
            "Use this skill when working with Ash Framework or any of its extensions. Always consult this when making any domain changes, features or fixes.",
          # Ash, and every extension you have installed
          usage_rules: [:ash, ~r/^ash_/]
        ]
      ]
    ]
  ]
end
```

Adjust `file` and `location` to match your agent. For example, Claude Code uses `CLAUDE.md` and `.claude/skills`.

If your agent doesn't support skills, include the rules in the file directly. Linking to them, rather than inlining them, keeps the file small:

```elixir
defp usage_rules do
  [
    file: "AGENTS.md",
    usage_rules: ["usage_rules:all", {:ash, link: :markdown}, {~r/^ash_/, link: :markdown}]
  ]
end
```

See the [`usage_rules` documentation](https://hexdocs.pm/usage_rules) for all of the available options.

### Syncing

Generate the files with:

```sh
mix usage_rules.sync
```

Run it again whenever you change the configuration, or add or update dependencies. Only the generated sections are replaced, so you can add your own instructions to the same files.

### Searching documentation

`usage_rules` also provides mix tasks for looking up documentation, which the `"usage_rules:all"` rules above tell your agent about:

```sh
# Docs for a module or function, at the version you have installed
mix usage_rules.docs Ash.Changeset.for_create

# Search the hexdocs of your dependencies
mix usage_rules.search_docs "policies" -p ash
```
