# Jira
- Site: warthogs.atlassian.net (cloudId 220bceb6-6b32-4813-90eb-68d67c9445db).
- Default project: KF (Charmed Kubeflow-ENG). Use it for JQL and issue creation unless I say otherwise.
- "Pulse" means the active sprint. "My issues" means assignee = currentUser().

# Charmcraft
- For packing charms, instead of using `charmcraft pack`, try to use the `charmcraftcache` binary with the command `ccc pack`. Only run `charmcraft pack` if the command fails (e.g. if there's no cache for that charm).
