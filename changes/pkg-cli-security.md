### Security

- Escaped embedded quotes, trailing backslashes (Win32 argv rules), and shell metacharacters (`%`, `$`, backticks, newlines) in `hew-pkg`'s Windows `shell_word_with` quoting helper.
