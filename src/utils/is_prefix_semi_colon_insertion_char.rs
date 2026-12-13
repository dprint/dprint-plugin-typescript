pub fn is_prefix_semi_colon_insertion_char(value: char) -> bool {
  // from: https://standardjs.com/rules.html#semicolons, along with `<`, which starts a jsx element
  // or type assertion that would otherwise be compared with what's before (ex. `a\n<b>c`)
  matches!(value, '[' | '(' | '`' | '+' | '*' | '/' | '-' | ',' | '.' | '<')
}
