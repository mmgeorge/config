use self::CommandTokenError as Error;
use super::shell::{self, CommandAnalysisFailure, CommandShell};

/// Describes shell text that cannot be decoded without changing its meaning.
#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum CommandTokenError {
    /// Ambiguous command quoting.
    #[error("ambiguous command quoting")]
    AmbiguousQuoting,
    /// Unsupported shell string encoding.
    #[error("unsupported shell string encoding")]
    UnsupportedStringEncoding,
    /// Unfinished shell escape.
    #[error("unfinished shell escape")]
    UnfinishedEscape,
    /// Unfinished Unicode shell escape.
    #[error("unfinished Unicode shell escape")]
    UnfinishedUnicodeEscape,
    /// Invalid Unicode shell escape.
    #[error("invalid Unicode shell escape")]
    InvalidUnicodeEscape,
    /// Invalid Nushell escape.
    #[error("invalid Nushell escape")]
    InvalidNushellEscape,
}

type Result<T> = std::result::Result<T, Error>;
use std::ops::Range;

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct CommandInvocation {
    pub shell: CommandShell,
    pub command_name: String,
    pub structural: bool,
    pub source: String,
    /// Identifies this invocation in the original input, including encoded launcher arguments.
    pub source_range: Range<usize>,
    pub token_list: Vec<String>,
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
/// Retains every resolved invocation and any failure preventing authorization.
pub struct CommandNormalization {
    /// Executable occurrences recovered before analysis completed or failed.
    pub invocation_list: Vec<CommandInvocation>,
    /// Failure that prevents using partial invocation results for authorization.
    pub failure: Option<CommandAnalysisFailure>,
}

/// Projects a command payload for presentation while retaining its original source coordinates.
pub struct CommandDisplay {
    pub source: String,
    pub shell: CommandShell,
    byte_range_list: Vec<Range<usize>>,
}

impl CommandInvocation {
    /// Identify literal file reads without treating searches, scripts, or output text as reads.
    pub fn read_paths(&self) -> Vec<String> {
        let invocation = self;
        let name = invocation
            .command_name
            .rsplit(['/', '\\'])
            .next()
            .unwrap_or(&invocation.command_name)
            .to_ascii_lowercase()
            .trim_end_matches(".exe")
            .to_owned();
        if name == "sed"
            && invocation
                .token_list
                .get(1)
                .is_none_or(|argument| argument != "-n")
        {
            return Vec::new();
        }
        let mut arguments = invocation.token_list.iter().skip(1);
        let mut paths = Vec::new();
        while let Some(argument) = arguments.next() {
            let option = if name == "get-content" {
                argument.to_ascii_lowercase()
            } else {
                argument.clone()
            };
            match (name.as_str(), option.as_str()) {
                ("get-content", "-path" | "-literalpath") => {}
                ("get-content", "-raw")
                | ("cat", "--" | "-n" | "-b")
                | ("open", "--raw" | "-r") => {}
                ("get-content", "-totalcount" | "-tail") | ("head" | "tail", "-n" | "-c") => {
                    if arguments
                        .next()
                        .and_then(|value| value.parse::<u64>().ok())
                        .is_none()
                    {
                        return Vec::new();
                    }
                }
                ("sed", "-n") => {
                    let Some(expression) = arguments.next() else {
                        return Vec::new();
                    };
                    if !expression.ends_with('p')
                        || !expression[..expression.len() - 1]
                            .chars()
                            .all(|character| character.is_ascii_digit() || character == ',')
                    {
                        return Vec::new();
                    }
                }
                (
                    "cat" | "get-content" | "head" | "tail" | "type" | "more" | "bat" | "open"
                    | "sed",
                    _,
                ) if !argument.starts_with('-') => paths.push(argument.clone()),
                _ => return Vec::new(),
            }
        }
        paths
    }
}

impl CommandDisplay {
    /// Summarizes literal file operations without changing execution or approval input.
    pub fn summary(&self) -> Option<String> {
        if self.source.chars().any(|character| {
            matches!(
                character,
                '\n' | '\r' | '|' | ';' | '&' | '<' | '>' | '$' | '`' | '(' | ')' | '{' | '}'
            )
        }) {
            return None;
        }
        let tokens = shell_tokens(&self.source, self.shell).ok()?;
        let command = tokens.first()?.text.as_str();
        let command = if self.shell == CommandShell::PowerShell {
            command.to_ascii_lowercase()
        } else {
            command.to_owned()
        };
        let arguments: Vec<&str> = tokens
            .iter()
            .skip(1)
            .map(|token| token.text.as_str())
            .collect();
        match command.as_str() {
            "get-content" | "cat" | "head" | "tail" => read_summary(&command, &arguments),
            "get-childitem" | "ls" => list_summary(&command, &arguments, self.shell),
            "select-string" | "grep" => search_summary(&command, &arguments),
            "open" if self.shell == CommandShell::Nushell => read_summary(&command, &arguments),
            "glob"
                if self.shell == CommandShell::Nushell
                    && arguments.len() == 1
                    && !arguments[0].starts_with('-') =>
            {
                Some(format!("Find files · {}", arguments[0]))
            }
            _ => None,
        }
    }

    /// Maps an executable occurrence through removed launchers and decoded argument quoting.
    pub fn project_range(&self, range: &Range<usize>) -> Option<Range<usize>> {
        let mut matched = self
            .byte_range_list
            .iter()
            .enumerate()
            .filter(|(_, original)| original.start < range.end && original.end > range.start);
        let first = matched.next()?.0;
        Some(first..matched.next_back().map_or(first, |(index, _)| index) + 1)
    }
}

fn read_summary(command: &str, arguments: &[&str]) -> Option<String> {
    let mut path = None;
    let mut range = None;
    let mut raw = false;
    let mut arguments = arguments.iter().copied();
    while let Some(argument) = arguments.next() {
        let option = if command == "get-content" {
            argument.to_ascii_lowercase()
        } else {
            argument.to_owned()
        };
        match (command, option.as_str()) {
            ("get-content", "-path" | "-literalpath") => {
                if path.is_some() {
                    return None;
                }
                path = Some(arguments.next()?);
            }
            ("get-content", "-totalcount" | "-tail") | ("head" | "tail", "-n" | "--lines") => {
                if range.is_some() {
                    return None;
                }
                let count = arguments.next()?.parse::<u64>().ok()?;
                let position = if command == "tail" || argument.eq_ignore_ascii_case("-tail") {
                    "last"
                } else {
                    "first"
                };
                range = Some(format!("{position} {count} lines"));
            }
            ("get-content", "-raw") | ("open", "--raw" | "-r") => raw = true,
            _ if !argument.starts_with('-') && path.is_none() => path = Some(argument),
            _ => return None,
        }
    }
    let path = path.filter(|path| !path.is_empty())?;
    if raw && range.is_some() {
        return None;
    }
    let range = range.or_else(|| {
        matches!(command, "head" | "tail").then(|| {
            format!(
                "{} 10 lines",
                if command == "head" { "first" } else { "last" }
            )
        })
    });
    let suffix = range.map_or_else(
        || if raw { " · raw".into() } else { String::new() },
        |range| format!(" · {range}"),
    );
    Some(format!("Read · {path}{suffix}"))
}

fn list_summary(command: &str, arguments: &[&str], shell: CommandShell) -> Option<String> {
    let mut path = None;
    let mut all = false;
    let mut long = false;
    let mut recursive = false;
    let mut filter = None;
    let mut arguments = arguments.iter().copied();
    while let Some(argument) = arguments.next() {
        let option = if command == "get-childitem" {
            argument.to_ascii_lowercase()
        } else {
            argument.to_owned()
        };
        match (command, option.as_str()) {
            ("get-childitem", "-path" | "-literalpath") => {
                if path.is_some() {
                    return None;
                }
                path = Some(arguments.next()?);
            }
            ("get-childitem", "-recurse") => recursive = true,
            ("get-childitem", "-force") | ("ls", "-a" | "--all") => all = true,
            ("ls", "-l") if shell != CommandShell::Nushell => long = true,
            ("ls", "-la" | "-al") if shell != CommandShell::Nushell => {
                all = true;
                long = true;
            }
            ("get-childitem", "-filter") => {
                if filter.is_some() {
                    return None;
                }
                filter = Some(arguments.next()?);
            }
            _ if !argument.starts_with('-') && path.is_none() => path = Some(argument),
            _ => return None,
        }
    }
    let mut title = format!("List · {}", path.unwrap_or("."));
    if recursive {
        title.push_str(" · recursive");
    }
    if all {
        title.push_str(" · all");
    }
    if long {
        title.push_str(" · long");
    }
    if let Some(filter) = filter {
        title.push_str(&format!(" · {filter}"));
    }
    Some(title)
}

fn search_summary(command: &str, arguments: &[&str]) -> Option<String> {
    let mut path = None;
    let mut pattern = None;
    let mut line_numbers = false;
    let mut arguments = arguments.iter().copied();
    while let Some(argument) = arguments.next() {
        let option = if command == "select-string" {
            argument.to_ascii_lowercase()
        } else {
            argument.to_owned()
        };
        match (command, option.as_str()) {
            ("select-string", "-path" | "-literalpath") => {
                if path.is_some() {
                    return None;
                }
                path = Some(arguments.next()?);
            }
            ("select-string", "-pattern") => {
                if pattern.is_some() {
                    return None;
                }
                pattern = Some(arguments.next()?);
            }
            ("grep", "-n" | "--line-number") if pattern.is_none() => line_numbers = true,
            ("grep", _) if !argument.starts_with('-') && pattern.is_none() => {
                pattern = Some(argument)
            }
            ("grep", _) if !argument.starts_with('-') && path.is_none() => path = Some(argument),
            _ => return None,
        }
    }
    let label = if command == "grep" {
        "Search"
    } else {
        "Search files"
    };
    let pattern = serde_json::to_string(pattern?).ok()?;
    Some(format!(
        "{label} · {pattern} · {}{}",
        path?,
        if line_numbers { " · line numbers" } else { "" }
    ))
}

/// Removes shell launchers from display text without changing permission or execution input.
pub fn display_command(command: &str, shell: CommandShell) -> CommandDisplay {
    let mut display = CommandDisplay {
        source: command.to_owned(),
        shell,
        byte_range_list: (0..command.len()).map(|index| index..index + 1).collect(),
    };
    // Permission analysis unwraps exactly the launchers `shell_script` accepts, so the display
    // never hides a launcher whose script is not the whole command that runs.
    for _ in 0..16 {
        let Some(script) = shell_script(&display.source, display.shell) else {
            break;
        };
        let byte_range_list = script
            .byte_range_list
            .into_iter()
            .map(|range| {
                display.byte_range_list[range.start].start
                    ..display.byte_range_list[range.end - 1].end
            })
            .collect();
        display = CommandDisplay {
            source: script.source,
            shell: script.shell,
            byte_range_list,
        };
    }
    display
}

pub fn command_token_list(command: &str) -> Result<Vec<String>> {
    let mut result = Vec::new();
    let mut current = String::new();
    let mut quote = None;
    let mut started = false;
    let mut character_stream = command.chars().peekable();
    while let Some(character) = character_stream.next() {
        if let Some(active_quote) = quote {
            if character == active_quote {
                quote = None;
            } else if character == '\\'
                && active_quote == '"'
                && character_stream
                    .peek()
                    .is_some_and(|next| matches!(next, '"' | '\\'))
            {
                current.push(character_stream.next().unwrap());
            } else {
                current.push(character);
            }
            continue;
        }
        if character == '\'' || character == '"' {
            quote = Some(character);
            started = true;
        } else if character.is_whitespace() {
            if started {
                result.push(std::mem::take(&mut current));
                started = false;
            }
        } else {
            current.push(character);
            started = true;
        }
    }
    if quote.is_some() {
        return Err(Error::AmbiguousQuoting);
    }
    if started {
        result.push(current);
    }
    Ok(result)
}

#[derive(Default)]
struct ShellToken {
    text: String,
    range: Range<usize>,
    byte_range_list: Vec<Range<usize>>,
    /// Holds an unquoted control or grouping operator, so the token ends or nests a command.
    bare_operator: bool,
}

impl ShellToken {
    fn append(&mut self, character: char, range: Range<usize>) {
        self.text.push(character);
        self.byte_range_list
            .extend(std::iter::repeat_n(range, character.len_utf8()));
    }
}

struct ShellScript {
    source: String,
    shell: CommandShell,
    byte_range_list: Vec<Range<usize>>,
}

pub(super) fn shell_token_list(command: &str, shell: CommandShell) -> Result<Vec<String>> {
    Ok(shell_tokens(command, shell)?
        .into_iter()
        .map(|token| token.text)
        .collect())
}

fn shell_tokens(command: &str, shell: CommandShell) -> Result<Vec<ShellToken>> {
    let mut result = Vec::new();
    let mut current = ShellToken::default();
    let mut quote = None;
    let mut started = false;
    let mut characters = command.char_indices().peekable();
    while let Some((offset, character)) = characters.next() {
        if quote.is_none() {
            let next = characters.peek().map(|(_, character)| *character);
            if !(!(matches!(shell, CommandShell::Bash | CommandShell::Zsh)
                && character == '$'
                && matches!(next, Some('\'' | '"')))
                && !(shell == CommandShell::PowerShell
                    && ((character == '@' && matches!(next, Some('\'' | '"')))
                        || matches!(character, '‘' | '’' | '“' | '”')))
                && !(shell == CommandShell::Nushell
                    && !started
                    && character == 'r'
                    && next == Some('#')))
            {
                return Err(Error::UnsupportedStringEncoding);
            }
        }
        if !started && !character.is_whitespace() {
            current.range.start = offset;
        }
        if let Some(active) = quote {
            if character == active {
                if shell == CommandShell::PowerShell
                    && characters
                        .peek()
                        .is_some_and(|(_, character)| *character == active)
                {
                    let (final_offset, final_character) = characters.next().unwrap();
                    current.append(character, offset..final_offset + final_character.len_utf8());
                } else {
                    quote = None;
                }
            } else if (shell == CommandShell::PowerShell && active == '"' && character == '`')
                || (matches!(shell, CommandShell::Bash | CommandShell::Zsh)
                    && active == '"'
                    && character == '\\'
                    && characters
                        .peek()
                        .is_some_and(|(_, next)| matches!(next, '"' | '\\' | '$' | '`' | '\n')))
                || (shell == CommandShell::Nushell && active == '"' && character == '\\')
            {
                let (decoded, end) = decode_shell_escape(&mut characters, shell, false)?;
                if let Some(decoded) = decoded {
                    current.append(decoded, offset..end);
                }
            } else {
                current.append(character, offset..offset + character.len_utf8());
            }
        } else if character == '\''
            || character == '"'
            || (shell == CommandShell::Nushell && character == '`')
        {
            quote = Some(character);
            started = true;
        } else if (shell == CommandShell::PowerShell && character == '`')
            || (matches!(shell, CommandShell::Bash | CommandShell::Zsh) && character == '\\')
        {
            let (decoded, end) = decode_shell_escape(&mut characters, shell, !started)?;
            if let Some(decoded) = decoded {
                current.append(decoded, offset..end);
                started = true;
            }
        } else if character.is_whitespace() {
            if started {
                current.range.end = offset;
                result.push(std::mem::take(&mut current));
                started = false;
            }
        } else {
            current.bare_operator |= matches!(
                character,
                ';' | '&' | '|' | '<' | '>' | '(' | ')' | '{' | '}'
            );
            current.append(character, offset..offset + character.len_utf8());
            started = true;
        }
    }
    if quote.is_some() {
        return Err(Error::AmbiguousQuoting);
    }
    if started {
        current.range.end = command.len();
        result.push(current);
    }
    Ok(result)
}

fn decode_shell_escape(
    characters: &mut std::iter::Peekable<std::str::CharIndices<'_>>,
    shell: CommandShell,
    at_word_boundary: bool,
) -> Result<(Option<char>, usize)> {
    let (offset, character) = characters.next().ok_or(Error::UnfinishedEscape)?;
    let mut end = offset + character.len_utf8();
    if character == '\n'
        && (matches!(shell, CommandShell::Bash | CommandShell::Zsh)
            || (shell == CommandShell::PowerShell && at_word_boundary))
    {
        return Ok((None, end));
    }
    if shell == CommandShell::PowerShell
        && at_word_boundary
        && character == '\r'
        && characters
            .peek()
            .is_some_and(|(_, character)| *character == '\n')
    {
        let (offset, _) = characters.next().unwrap();
        return Ok((None, offset + 1));
    }
    if matches!(shell, CommandShell::Bash | CommandShell::Zsh) {
        return Ok((Some(character), end));
    }
    let decoded = match character {
        '0' => '\0',
        'a' => '\u{7}',
        'b' => '\u{8}',
        'e' => '\u{1b}',
        'f' => '\u{c}',
        'n' => '\n',
        'r' => '\r',
        't' => '\t',
        'v' if shell == CommandShell::PowerShell => '\u{b}',
        'u' => {
            if !(characters
                .next()
                .is_some_and(|(_, character)| character == '{'))
            {
                return Err(Error::InvalidUnicodeEscape);
            }
            let mut digits = String::new();
            loop {
                let (offset, character) =
                    characters.next().ok_or(Error::UnfinishedUnicodeEscape)?;
                end = offset + character.len_utf8();
                if character == '}' {
                    break;
                }
                if !(character.is_ascii_hexdigit() && digits.len() < 6) {
                    return Err(Error::InvalidUnicodeEscape);
                }
                digits.push(character);
            }
            u32::from_str_radix(&digits, 16)
                .ok()
                .and_then(char::from_u32)
                .ok_or(Error::InvalidUnicodeEscape)?
        }
        character
            if shell == CommandShell::PowerShell
                || matches!(
                    character,
                    '\\' | '"' | '\'' | '/' | '(' | ')' | '{' | '}' | '$' | '^' | '#' | '|' | '~'
                ) =>
        {
            character
        }
        _ => return Err(Error::InvalidNushellEscape),
    };
    Ok((Some(decoded), end))
}

pub fn normalize_command(command: &str) -> CommandNormalization {
    normalize_command_in(command, CommandShell::default())
}

pub fn normalize_command_in(command: &str, shell: CommandShell) -> CommandNormalization {
    normalize_nested(command, shell, 0)
}

fn normalize_nested(command: &str, shell: CommandShell, depth: usize) -> CommandNormalization {
    if depth >= 16 {
        return CommandNormalization {
            failure: Some(CommandAnalysisFailure::Incomplete(
                "nested shell analysis budget exhausted".into(),
            )),
            ..Default::default()
        };
    }
    if let Some(script) = shell_script(command, shell) {
        return normalize_script(script, depth, 0);
    }
    let parsed = shell::parse(command, shell);
    if parsed.failure.is_some() {
        return parsed;
    }
    let mut result = CommandNormalization::default();
    for invocation in parsed.invocation_list {
        let executable = invocation.token_list[0].to_ascii_lowercase();
        let nested_shell = CommandShell::from_executable(&executable);
        if nested_shell == CommandShell::Unknown
            || (nested_shell == CommandShell::Nushell
                && nushell_file_arguments(invocation.token_list.iter().skip(1).map(String::as_str)))
        {
            if matches!(executable.as_str(), "cmd" | "fish") {
                result.failure.get_or_insert_with(|| {
                    CommandAnalysisFailure::Unsupported(format!("shell {executable}"))
                });
            }
            result.invocation_list.push(invocation);
            continue;
        }
        let Some(script) = shell_script(&invocation.source, shell) else {
            result.failure.get_or_insert_with(|| {
                CommandAnalysisFailure::Unsupported("shell launcher arguments".into())
            });
            result.invocation_list.push(invocation);
            continue;
        };
        let nested = normalize_script(script, depth, invocation.source_range.start);
        if result.failure.is_none() {
            result.failure = nested.failure;
        }
        result.invocation_list.extend(nested.invocation_list);
    }
    result
}

fn nushell_file_arguments<'a>(arguments: impl Iterator<Item = &'a str>) -> bool {
    for argument in arguments {
        match argument {
            "-n" | "--no-config-file" | "--no-history" | "--no-std-lib" | "--stdin" | "-l"
            | "--login" => continue,
            _ => {
                return !argument.is_empty()
                    && !argument.starts_with('-')
                    && !argument.contains(['$', '`', '*', '?', '[', ']', '{', '}', '(', ')', '~']);
            }
        }
    }
    false
}

/// Decode a POSIX-quoted argument vector before interpreting the launched shell's script.
pub fn command_from_posix_arguments(encoded: &str) -> Option<(String, CommandShell)> {
    command_from_arguments(shlex::split(encoded)?)
}

/// Recover the exact script passed to a launcher, or quote a direct invocation as Bash.
pub fn command_from_arguments(mut arguments: Vec<String>) -> Option<(String, CommandShell)> {
    if arguments.first()?.is_empty() {
        return None;
    }
    if let Some((marker, shell)) = shell_script_argument(&arguments) {
        return Some((arguments.swap_remove(marker + 1), shell));
    }
    let command = shlex::try_join(arguments.iter().map(String::as_str)).ok()?;
    Some((command, CommandShell::Bash))
}

pub fn shell_script_argument(tokens: &[String]) -> Option<(usize, CommandShell)> {
    let shell = CommandShell::from_executable(tokens.first()?);
    if shell == CommandShell::Unknown
        || (shell == CommandShell::Nushell
            && nushell_file_arguments(tokens.iter().skip(1).map(String::as_str)))
    {
        return None;
    }
    let marker = tokens.iter().position(|token| match shell {
        CommandShell::PowerShell => {
            token.eq_ignore_ascii_case("-command") || token.eq_ignore_ascii_case("-c")
        }
        CommandShell::Nushell => matches!(token.as_str(), "-c" | "--commands"),
        _ => matches!(token.as_str(), "-c" | "-lc" | "-ic" | "-lic"),
    })?;
    if marker + 2 != tokens.len()
        || !tokens[1..marker].iter().all(|token| {
            matches!(
                token.to_ascii_lowercase().as_str(),
                "-noprofile"
                    | "-nologo"
                    | "-noninteractive"
                    | "--no-config-file"
                    | "--no-history"
                    | "--no-std-lib"
                    | "-l"
            )
        })
    {
        return None;
    }
    Some((marker, shell))
}

/// Recover the script of a launcher that is the whole command, such as `bash -lc '...'`.
///
/// An unquoted operator anywhere in the source ends or nests a command in the outer shell, so
/// text after it belongs to that shell and the launcher is not the whole command.
fn shell_script(source: &str, input_shell: CommandShell) -> Option<ShellScript> {
    let mut tokens = shell_tokens(source, input_shell).ok()?;
    if tokens.iter().any(|token| token.bare_operator) {
        return None;
    }
    let token_text = tokens
        .iter()
        .map(|token| token.text.clone())
        .collect::<Vec<_>>();
    let (marker, shell) = shell_script_argument(&token_text)?;
    let script = tokens.swap_remove(marker + 1);
    let argument = &source[script.range.clone()];
    if !argument.starts_with('\'') && (argument.contains('$') || argument.contains('`')) {
        return None;
    }
    Some(ShellScript {
        source: script.text,
        shell,
        byte_range_list: script.byte_range_list,
    })
}

fn normalize_script(
    script: ShellScript,
    depth: usize,
    source_offset: usize,
) -> CommandNormalization {
    let mut result = normalize_nested(&script.source, script.shell, depth + 1);
    for invocation in &mut result.invocation_list {
        if let Some((first, last)) = script
            .byte_range_list
            .get(invocation.source_range.start)
            .zip(
                invocation
                    .source_range
                    .end
                    .checked_sub(1)
                    .and_then(|index| script.byte_range_list.get(index)),
            )
        {
            invocation.source_range = source_offset + first.start..source_offset + last.end;
        } else {
            result.failure.get_or_insert_with(|| {
                CommandAnalysisFailure::Incomplete("nested shell source mapping failed".into())
            });
        }
    }
    result
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn command_summaries_preserve_unrecognized_or_compound_sources() {
        for (shell, source) in [
            (CommandShell::PowerShell, "rg -n TODO src"),
            (CommandShell::Bash, "rg -n TODO src"),
            (CommandShell::Nushell, "rg -n TODO src"),
            (
                CommandShell::PowerShell,
                "Get-Content src/main.rs; Remove-Item other.rs",
            ),
            (
                CommandShell::PowerShell,
                "Get-Content src/main.rs | Select-Object -First 5",
            ),
            (CommandShell::PowerShell, "Get-Content src/main.rs -Unknown"),
            (CommandShell::Bash, "cat src/main.rs && touch other.rs"),
            (CommandShell::Bash, "cat $(find src)"),
            (CommandShell::Bash, "cat src/main.rs > other.rs"),
            (CommandShell::Bash, "head -N 40 src/main.rs"),
            (CommandShell::Bash, "grep -n TODO src/main.rs other.rs"),
            (CommandShell::Bash, "grep -e TODO src/main.rs"),
            (CommandShell::Bash, "open src/main.rs"),
            (CommandShell::Nushell, "open --raw src/main.rs | lines"),
            (CommandShell::Nushell, "ls --unknown src"),
        ] {
            let display = display_command(source, shell);
            assert!(display.summary().is_none(), "{source}");
            assert_eq!(display.source, source);
        }
    }

    /// A launcher is hidden only when it is the whole command, so the display matches execution.
    #[test]
    fn display_strips_only_launchers_that_are_the_whole_command() {
        for (shell, source) in [
            (
                CommandShell::PowerShell,
                r#"nu -c "sleep 45sec"; "exit code: $LASTEXITCODE""#,
            ),
            (
                CommandShell::Bash,
                r#"nu -c "sleep 45sec"; echo "exit code: $?""#,
            ),
            (CommandShell::PowerShell, r#"nu -c "sleep 45sec";"#),
            (CommandShell::Bash, "bash -c 'git status'|tee out.txt"),
            (CommandShell::Bash, "bash -c echo hi"),
            (CommandShell::PowerShell, "pwsh -Command git status"),
        ] {
            assert_eq!(display_command(source, shell).source, source, "{source}");
        }
        for (shell, source, expected) in [
            (
                CommandShell::PowerShell,
                r#"pwsh -NoProfile -Command "git status""#,
                "git status",
            ),
            (CommandShell::Bash, "bash -lc 'git status'", "git status"),
            (
                CommandShell::PowerShell,
                r#"nu -c "sleep 45sec""#,
                "sleep 45sec",
            ),
        ] {
            assert_eq!(display_command(source, shell).source, expected, "{source}");
        }
    }

    /// Text after an unquoted operator belongs to the outer shell, not to the launched script.
    #[test]
    fn analyzes_commands_after_a_launcher_in_the_outer_shell() {
        let result = normalize_command_in("nu -c 'ls';ri", CommandShell::PowerShell);
        let alias = result
            .invocation_list
            .iter()
            .find(|invocation| invocation.command_name.eq_ignore_ascii_case("ri"))
            .unwrap_or_else(|| panic!("ri was not analyzed: {result:?}"));
        assert_eq!(alias.shell, CommandShell::PowerShell);
    }

    #[test]
    fn splits_compounds_without_splitting_quoted_separators() {
        let result = normalize_command("git status && rg \"a|b\" src | Select-Object -First 1");
        assert!(result.failure.is_none());
        assert_eq!(result.invocation_list.len(), 3);
        assert_eq!(result.invocation_list[0].token_list[0], "git");
        assert_eq!(result.invocation_list[2].token_list[0], "Select-Object");
    }

    #[test]
    fn unwraps_windows_shell_launchers_without_losing_path_separators() {
        let result = normalize_command(
            r#""C:\Program Files\PowerShell\7\pwsh.exe" -NoProfile -Command "git commit -m test""#,
        );
        assert!(result.failure.is_none());
        assert_eq!(
            result.invocation_list,
            vec![CommandInvocation {
                shell: CommandShell::PowerShell,
                command_name: "git".into(),
                structural: false,
                source: "git commit -m test".into(),
                source_range: 62..80,
                token_list: vec!["git".into(), "commit".into(), "-m".into(), "test".into()],
            }]
        );
    }
}
