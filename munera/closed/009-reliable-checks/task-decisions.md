# Task decisions

One task holds the three corrections because each is one small change to a check. Use a commit for each, so that each can be reverted alone. An error for an uncompressed digest is an intended change for direct callers of `transform`.
