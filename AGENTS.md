# AI Agents Project Rules

This is a editor for multiple languages, include debug XDEBUG php

## Implementation

* Big task split it to subtasks, for not lose the whole quota on one big task, and can continue with next task next day if ranout of quota
* Read documents in `help` folder
* Try to update the documents (README/HELP etc) instead to update the code based on document

## Compile

- Use Lazarus/FPC that exists in the system, do not use Delphi

## Libraries

You have full access to the current folder and this relative paths.

- `.\`
- `..\minilib`
- `..\miniCtrls`
- `..\miniLua\`

## Git Commit Guidelines

- Do not commit without being asked to commit.
- Do not add ignored files.
- Do not add untracked files that you did not generate yourself; leave them untracked.
- Whenever you are asked to make a git commit, you must identify and include your active model name at end of comment and as the git author but do not change email in git.

## Testing Framework Architecture

- Leave test files after finishing.
- When testing game engine all test files must be stored strictly within the `temp/` directory at the root of the repository.
- Do not create or co-locate test files inside the application source directories.