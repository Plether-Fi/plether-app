import { parse, TYPE, type MessageFormatElement } from '@formatjs/icu-messageformat-parser'

// Transform only literal runs. Names, rich text slots, plural rules and # stay executable.
export function pseudolocalize(message: string, rtl: boolean) {
  function transform(nodes: MessageFormatElement[]) {
    for (const node of nodes) {
      if (node.type === TYPE.literal) {
        node.value = node.value.replace(/[a-z]+/gi, word =>
          rtl ? 'ع' + word + 'ب' : word.replace(/[aeiou]/g, vowel => vowel + vowel))
      } else if (node.type === TYPE.select || node.type === TYPE.plural) {
        for (const option of Object.values(node.options)) transform(option.value)
      } else if (node.type === TYPE.tag) transform(node.children)
    }
  }
  const ast = parse('⟦' + message + '⟧')
  transform(ast)
  return ast
}
