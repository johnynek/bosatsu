import { Compartment } from '@codemirror/state'
import type { EditorView } from '@codemirror/view'
import { createEditor, highlighting } from './editor'
import type { Highlighter } from './language'

/** The class of an element that, put around a `<textarea>`, shows a code
 *  editor in the text box's place.
 *
 *  The text box stays the page's: the editor starts with the text in it, and
 *  each change is written back to it and announced with an `input` event, as
 *  if it had been typed there. A page that listens to the text box needs to
 *  know nothing about the editor, and one where the element was never defined
 *  still has its text box. The text box has to be inside the element by the
 *  time the element enters the page.
 *
 *  @param highlighter the grammar, or nothing if it could not be loaded, in
 *    which case the text is left plain. It is asked for by each editor, so it
 *    should load the grammar once and remember it.
 */
export function editorElement(
  highlighter: () => Promise<Highlighter | undefined>,
): CustomElementConstructor {
  return class extends HTMLElement {
    private view: EditorView | undefined

    connectedCallback(): void {
      const area = this.querySelector('textarea')
      if (this.view !== undefined || area === null) return

      const language = new Compartment()
      const view = createEditor(this, {
        text: area.value,
        hint: area.placeholder,
        label: area.getAttribute('aria-label') ?? area.placeholder,
        language,
        onChange: text => {
          area.value = text
          area.dispatchEvent(new Event('input', { bubbles: true }))
        },
      })
      area.hidden = true
      this.view = view

      void highlighter().then(loaded => {
        // The element may have left the page while the grammar loaded.
        if (loaded !== undefined && this.view === view) {
          view.dispatch({ effects: language.reconfigure(highlighting(loaded)) })
        }
      })
    }

    disconnectedCallback(): void {
      // Back to the text box, which has the text: put in a page again, the
      // element starts a new editor from it.
      this.view?.destroy()
      this.view = undefined
      const area = this.querySelector('textarea')
      if (area !== null) area.hidden = false
    }
  }
}
