# class annotation_fragment {#class-annotation_fragment}

An annotation_fragment is a fragment that shows a text behind the line of the
editor that holds the last character of the fragment.  This text is not part
of the text_buffer, so it is not saved, copied or searched and the user cannot
edit it.  It can be used to show, e.g., the value of a variable or a
warning.  For example, this shows _X = 1_ behind the first line:

	new(V, view),
	send(V, contents, 'p(X) :-\n    q(X).\n'),
	new(_, annotation_fragment(V, 2, 1, '<b>X</b> = 1')),
	send(V, open).

As any fragment, an annotation moves along with the text if the text is
edited.  It is destroyed if its text is deleted.  If the line is wrapped,
the annotation is behind the last part.  Annotations of the same line are
shown in the order of their position.  If there is not enough space, this is
divided over the annotations and long annotations are cut.  The last ones are not
shown if this leaves hardly any space.

Annotations are shown by all editors of the text_buffer.  To tell them from the
text, annotations have a background and their text is translucent.  The defaults
are the class variables `text_image.annotation_colour`,
`text_image.annotation_background` and `text_image.annotation_opacity`.

Use `text_image<-annotation` to find the annotation below the pointer.  If a
subclass defines `<-popup`, PceEmacs shows this menu if the user clicks the
annotation using the right mouse button.

@see class markup_text
@see class fragment
@see text_buffer<-annotations

## Instance variables {#class-annotation_fragment-instvars}

- annotation_fragment<->markup: char_array
    The text, using Pango markup as class markup_text.  The text must be a
    single line.  Setting it to invalid markup raises a syntax error and leaves
    the markup unchanged.

- annotation_fragment<->font: [font]
    Font for text that has no font in the markup.

    **Defaults**: @default, use the font at the end of the line.

- annotation_fragment<->colour: [colour]
    Colour for text that has no colour in the markup.

    **Defaults**: @default, use `text_image.annotation_colour`.

- annotation_fragment<->background: [colour]*
    Background of the annotation.  If @nil, it has no background.

    **Defaults**: @default, use `text_image.annotation_background`.

## Send methods {#class-annotation_fragment-send}

- annotation_fragment->initialise: text=text_buffer, start=int, length=int, markup=char_array, style=[name]
    Create an annotation for a range of the text.  See `fragment->initialise`.  If
    `style` is given, the text of the fragment is also shown using this style.

- annotation_fragment->emptied:
    Called if the text of the fragment is deleted.  Destroys the annotation.

## Get methods {#class-annotation_fragment-get}

- annotation_fragment<-text: string
    The annotation without the markup.
