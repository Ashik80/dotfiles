---
name: ssh-host-alias
description: "Set up a reusable SSH host alias (e.g. `ssh laptop`) plus agent memory so future sessions resolve a short machine name to host/user/key without repeating the IP. Use when adding a new machine, explaining/testing SSH aliases, or copying via scp alias."
---

# SSH host alias setup

Two separate layers are both required: SSH config makes the terminal alias work; saved agent memory makes the agent know the alias. SSH config alone does not teach the agent.

## Setup for a new machine

1. On the target, enable the SSH server. Note its IP (Tailscale IP `100.64.x.x` is easiest / private), username, and hostname.
2. Copy the local public key once (skip if already authorized):
   ```bash
   ssh-copy-id -i ~/.ssh/personal.pub <user>@<ip>
   ```
3. Add a block to `~/.ssh/config` on the local/phone machine:
   ```sshconfig
   Host laptop sazim
       HostName 100.64.222.0
       User ashik
       IdentityFile ~/.ssh/personal
       IdentitiesOnly yes
   ```
   The `Host` line may list multiple aliases (short name + remote hostname).
4. Restrict permissions and test passwordless:
   ```bash
   chmod 600 ~/.ssh/config
   ssh laptop 'hostname'   # expect remote hostname, no password
   ```
5. Verify copying works through the alias, e.g. to phone shared storage:
   ```bash
   scp -r laptop:/home/ashik/Pictures/<dir> ~/storage/shared/
   ```
   Verify the file list/size matches on both sides after a copy.
6. Persist to agent memory: tell the agent `remember <alias> is <user>@<ip> via ssh, key ...`. Save one compact bullet (alias, HostName/IP, user, key, remote hostname, OS/arch) so future sessions do not guess the IP.

## Pitfalls

- Long form `ssh -i ~/.ssh/personal ashik@100.64.222.0` is equivalent; the alias just reads `~/.ssh/config`.
- A Tailscale `100.64.x.x` address only works when Tailscale is up on both devices.
- `IdentitiesOnly yes` prevents SSH trying other keys/agent identities before the intended one.
- If `ssh laptop` prompts for a password, the key was not copied or `IdentityFile` path is wrong — fix that before blaming the alias.
