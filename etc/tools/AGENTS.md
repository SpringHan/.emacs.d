# Emacs tools files

## Introduction

The files in current directory are the single-file Emacs packages.

## Principles

**These are the rules you must follow**:

1. Using English to write the comments in code.
2. Only add new function when it's necessary, in order to make the code more readable.
3. You can get the git repository info, but **never** execute commands that can change git status without my order.
4. Keep comments concise and explain why the code does something rather than what it does, so they serve as a record of pitfalls and lessons learned.
5. This directory is only a part of user's emacs config, you should make your modifications only affect files in current workspace.
6. When testing the files, you should launch new process to run it, **never** affect the running Emacs process the user is using.
