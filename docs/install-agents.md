# Install agents

This guide shows how to install an agent into Claude Code and Codex, and
how to find it in each tool. Agents install, upgrade, and uninstall the
same way skills do, so [Install skills](install-skills.md) covers the
rest. For where the files go, see [Installs](installs.md).

## Install an agent

1. List the agents in your catalogs:

   ```sh
   pantry list --type agent
   ```

2. Check that the agent's `works with` line lists your tool:

   ```sh
   pantry show CATALOG/AGENT
   ```

3. Install it:

   ```sh
   pantry install CATALOG/AGENT
   ```

4. Read the plan, then type `y` to install. The plan shows each folder
   the agent goes into, one per tool:

   ```
   install demo/test-writer
     from: the catalog demo at 4a5c025, components/test-writer
     into: /home/you/.claude/agents/test-writer (claude-code)
           /home/you/.codex/agents/test-writer (codex)
   ```

   When the agent has another name in its tool, an `agent name:` line
   shows it, such as `agent name: review-bot`.

## Find the agent in each tool

- **Claude Code:** run `/agents`. The agent is listed under its name.
  Start a new session if Claude Code was running during the install.
- **Codex:** start a new session. Codex loads agents when a session
  starts.

Both tools know the agent by the `name` inside its file. That's the
entry's name, or the `agent name:` the plan showed.
