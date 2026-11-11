use unicode_width::UnicodeWidthStr;

use super::*;

/// The spaces after the text before a value (ex. `a:` of `a: 1`) that align the value
/// with the values of the other members in its group.
#[derive(Clone, Copy)]
pub(crate) struct AlignPadding {
  /// The column of the value from the start of the line without the spaces.
  column: u32,
  spaces: u32,
}

/// Stores the spaces that align the values of the members (ex. variable statements
/// or object properties) on consecutive lines, so a blank line, a comment on its
/// own line or a member on multiple lines ends a group.
///
/// Another member that isn't aligned (ex. a statement without a value) ends the group,
/// unless `skip_other_members` is true for the properties of an object or type, so a
/// shorthand property or a method between them doesn't split them up.
pub(super) fn store_align_paddings<'a>(members: &[Node<'a>], skip_other_members: bool, context: &mut Context<'a>) {
  if !context.config.align_assignments {
    return;
  }

  let mut group = Vec::new();
  let mut key_widths_ln_sum = 0.0;
  let mut last_member_end: Option<SourcePos> = None;
  for &member in members {
    if let Some(last_member_end) = last_member_end {
      // a blank line or a comment on its own line between the members ends the group, and the file
      // text is already formatted (see `format_text.rs`), so its blank lines are the ones that are kept
      let text_between = SourceRange::new(last_member_end, member.start()).text_fast(context.program);
      if text_between.matches('\n').count() > 1 {
        store_group_align_paddings(&mut group, context);
      }
    }
    let member_end = get_member_end(member, context);
    match get_align_member(member, member_end, context) {
      Some(align_member) => {
        // a type isn't aligned with a value (ex. `a: string;` and `b = 1;` in a class)
        if group.last().is_some_and(|last_member| last_member.op_width != align_member.op_width) {
          store_group_align_paddings(&mut group, context);
        }
        if let Some(key_width) = align_member.key_width {
          if is_key_width_outlier(key_width, &group, key_widths_ln_sum) {
            store_group_align_paddings(&mut group, context);
          }
          if group.is_empty() {
            key_widths_ln_sum = 0.0;
          }
          key_widths_ln_sum += f64::from(key_width).ln();
        }
        group.push(align_member);
      }
      None if !skip_other_members => store_group_align_paddings(&mut group, context),
      None => {}
    }
    last_member_end = Some(member_end);
    // a member on multiple lines is aligned with the members before it, but ends the group
    if member.start_line_fast(context.program) != member_end.end_line_fast(context.program) {
      store_group_align_paddings(&mut group, context);
    }
  }
  store_group_align_paddings(&mut group, context);

  /// Gets the end of a member without a semi-colon that's on the next line, which
  /// asi keeps before a statement that starts with a paren, bracket or template.
  fn get_member_end<'a>(member: Node<'a>, context: &Context<'a>) -> SourcePos {
    match member.tokens_fast(context.program) {
      [.., previous_token, token]
        if token.kind == TokenKind::Semicolon && token.start_line_fast(context.program) > previous_token.end_line_fast(context.program) =>
      {
        previous_token.end()
      }
      _ => member.end(),
    }
  }

  struct AlignMember {
    /// The start of the node after the operator, which is the type annotation for a `:` of a type.
    value_start: SourcePos,
    /// The column of the value from the start of the line.
    column: u32,
    /// The width of the line the value starts on.
    line_width: u32,
    /// The width of the operator and the space between the text before it and the value, which is 0 for `=`.
    op_width: u32,
    /// The width of the key of an object property.
    key_width: Option<u32>,
  }

  /// Gets whether the key of an object property is so much longer or shorter than the keys before
  /// it in the group that aligning them would push the values far from their keys. The thresholds
  /// are the ones gofmt uses for the keys of a composite literal.
  fn is_key_width_outlier(key_width: u32, group: &[AlignMember], key_widths_ln_sum: f64) -> bool {
    const SMALL_KEY_WIDTH: u32 = 40;
    const MAX_RATIO: f64 = 2.5;
    let Some(previous_key_width) = group.last().and_then(|member| member.key_width) else {
      return false;
    };
    if previous_key_width <= SMALL_KEY_WIDTH && key_width <= SMALL_KEY_WIDTH {
      return false;
    }

    let geometric_mean = (key_widths_ln_sum / group.len() as f64).exp();
    let ratio = f64::from(key_width) / geometric_mean;
    ratio * MAX_RATIO <= 1.0 || ratio >= MAX_RATIO
  }

  fn store_group_align_paddings(group: &mut Vec<AlignMember>, context: &mut Context) {
    let max_column = group.iter().map(|member| member.column).max().unwrap_or(0);
    for member in group.drain(..) {
      // the spaces never make a line go over the line width, so that they don't change what's on which line
      let spaces = max_column - member.column;
      if spaces > 0 && member.line_width + spaces <= context.config.line_width {
        let padding = AlignPadding { column: member.column, spaces };
        context.store_align_padding(member.value_start, padding);
      }
    }
  }

  /// Gets a member whose value can be aligned, which is measured from the file text
  /// (it's already formatted, see `format_text.rs`).
  fn get_align_member<'a>(member: Node<'a>, member_end: SourcePos, context: &Context<'a>) -> Option<AlignMember> {
    // a member with an ignore comment is kept as is, so it isn't aligned
    if get_has_ignore_comment(&member.leading_comments_fast(context.program), member, context) {
      return None;
    }
    let is_object_property = matches!(member, Node::ObjectProperty(_));
    let value: Node<'a> = match member {
      Node::VariableDeclaration(decl) => get_var_decl_value(decl)?,
      Node::ExportDeclaration(decl) => match &decl.declaration {
        Declaration::VariableDeclaration(decl) => get_var_decl_value(decl)?,
        _ => return None,
      },
      Node::PropertyDefinition(prop) => get_class_prop_value(prop.value.as_ref(), prop.type_annotation.as_deref())?,
      Node::AccessorProperty(prop) => get_class_prop_value(prop.value.as_ref(), prop.type_annotation.as_deref())?,
      Node::TSEnumMember(member) => member.initializer.as_ref()?.into_node(),
      Node::ObjectProperty(prop) if prop.kind == PropertyKind::Init && !prop.method && !prop.shorthand => (&prop.value).into_node(),
      Node::TSPropertySignature(prop) => prop.type_annotation.as_deref()?.into_node(),
      Node::TSIndexSignature(signature) => (&*signature.type_annotation).into_node(),
      _ => return None,
    };
    let (op_start, op_width) = match value {
      // the type annotation starts at its colon
      Node::TSTypeAnnotation(_) => (value.start(), if context.config.type_annotation_space_before_colon { 3 } else { 2 }),
      _ => (context.token_finder.get_previous_token(&value)?.start(), if is_object_property { 2 } else { 0 }),
    };
    let value_text_start = match value {
      Node::TSTypeAnnotation(type_ann) => type_ann.type_annotation.start(),
      _ => value.start(),
    };
    let text_lines = context.program.text_info();
    let line_index = member.start_line_fast(context.program);
    if value_text_start.start_line_fast(context.program) != line_index {
      return None;
    }
    let line_start = text_lines.line_start(line_index);
    // a member after something else on its line (ex. a comment or the open brace of a single line object) isn't aligned
    if !SourceRange::new(line_start, member.start()).text_fast(context.program).trim().is_empty() {
      return None;
    }
    let mut line_end = text_lines.line_end(line_index);
    if member_end.end_line_fast(context.program) == line_index {
      let is_on_line = |token: &&TokenAndSpan| token.start_line_fast(context.program) == line_index;
      let separator = member_end.next_token_fast(context.program).filter(is_on_line);
      let code_end = match separator {
        Some(token) if matches!(token.kind, TokenKind::Comma | TokenKind::Semicolon) => token.end(),
        _ => member_end,
      };
      // a member before something else on its line (ex. the next member of a hanging list) isn't aligned
      if code_end.next_token_fast(context.program).filter(is_on_line).is_some() {
        return None;
      }
      // a line comment after the member isn't measured, because it stays on the line when it goes over the line width
      if SourceRange::new(code_end, line_end).text_fast(context.program).trim_start().starts_with("//") {
        line_end = code_end;
      }
    } else {
      // an object property on multiple lines starts a new group, so it isn't aligned with the ones before it
      if is_object_property {
        return None;
      }
      // the spaces could change how a value on multiple lines is laid out, unless only its open token is on the line
      let value_line_text = SourceRange::new(value_text_start, line_end).text_fast(context.program).trim_end();
      if !["{", "[", "("].contains(&value_line_text) {
        return None;
      }
    }
    let text = SourceRange::new(member.start(), op_start).text_fast(context.program).trim_end();
    let line_text = SourceRange::new(line_start, line_end).text_fast(context.program);
    // measured like the printer measures the columns, which counts a tab as the indent width
    let indent_width = context.config.indent_width as u32;
    let get_width = |text: &str| text.split('\t').map(|part| part.width() as u32).sum::<u32>() + text.matches('\t').count() as u32 * indent_width;
    let text_width = get_width(text);
    Some(AlignMember {
      value_start: value.start(),
      column: text_width + op_width,
      line_width: get_width(line_text),
      op_width,
      key_width: is_object_property.then_some(text_width),
    })
  }

  /// Gets the value of a class property, or its type when it doesn't have a value.
  fn get_class_prop_value<'a>(value: Option<&'a Expression<'a>>, type_ann: Option<&'a TSTypeAnnotation<'a>>) -> Option<Node<'a>> {
    match value {
      Some(value) => Some(value.into_node()),
      None => type_ann.map(|type_ann| type_ann.into_node()),
    }
  }

  /// Gets the value of a variable statement with a single declarator, or its type when it doesn't have a value.
  fn get_var_decl_value<'a>(decl: &'a VariableDeclaration<'a>) -> Option<Node<'a>> {
    match decl.declarations.as_slice() {
      [decl] => match (&decl.init, &decl.id) {
        (Some(init), _) => Some(init.into_node()),
        (None, BindingPattern::BindingIdentifier(_)) => decl.type_annotation.as_deref().map(|type_ann| type_ann.into_node()),
        _ => None,
      },
      _ => None,
    }
  }
}

/// Generates the spaces that align a value, which are only added when the text
/// before the value has the width it has in the file text (ex. when it starts the line).
pub(super) fn gen_align_padding<'a>(padding: Option<AlignPadding>, context: &Context<'a>) -> PrintItems<'a> {
  let Some(padding) = padding else {
    return PrintItems::new(context.arena);
  };
  let mut spaces = PrintItems::new(context.arena);
  for _ in 0..padding.spaces {
    spaces.push_space();
  }
  if_true(
    "alignPaddingIfExpectedColumn",
    context.arena.alloc_resolver(move |condition_context| {
      let writer_info = &condition_context.writer_info;
      Some(writer_info.column_number == writer_info.line_start_column_number() + padding.column)
    }),
    spaces,
  )
  .into_print_items(context.arena)
}
