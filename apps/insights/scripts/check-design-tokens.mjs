import { readdirSync, readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { fileURLToPath } from 'node:url'
import postcss from 'postcss'
import ts from 'typescript'

const root = resolve(import.meta.dirname, '..')
const read = file => readFileSync(resolve(root, file), 'utf8')
const tokens = postcss.parse(read('src/tokens.css'))
const spaces = new Set([0])
const breakpoints = new Map()
const typeSizes = new Set()
tokens.walkDecls(/^--space-\d+$/, ({ prop }) => spaces.add(Number(prop.slice('--space-'.length)) / 4))
tokens.walkDecls(/^--breakpoint-\w+$/, ({ prop, value }) => breakpoints.set(prop.slice('--breakpoint-'.length), value))
tokens.walkDecls(/^--text-\w+$/, ({ prop }) => typeSizes.add(prop.slice('--text-'.length)))
const widths = new Set(breakpoints.values())
if (spaces.size === 1 || !widths.size) throw new Error('Missing spacing or breakpoint definitions in src/tokens.css')

// Keep fluid tracks, environment insets, data-driven geometry and one-pixel rules.
const property = /^(?:(?:padding|margin|inset|grid-template)(?:-.+)?|(?:min-|max-)?(?:width|height|inline-size|block-size)|(?:row-|column-)?gap|flex-basis|font|font-size|line-height|border(?:-\w+)*-radius|top|right|bottom|left)$/
const fixedSize = /\d+(?:px|r?em|pt)(?![a-z])/i
const spacing = /(?:^|:)!?-?(?:[mp][trblxyse]?|gap(?:-[xy])?|space-[xy])-([\d.]+)!?$/
const arbitrary = /(?:^|:)!?-?(?:[mp][trblxyse]?|gap(?:-[xy])?|space-[xy]|(?:min-|max-)?[wh]|size|basis|grid-(?:cols|rows)|text|leading|rounded(?:-\w+)?|inset(?:-[xy])?|top|right|bottom|left)-\[/

function checkUtility(name) {
  const step = name.match(spacing)?.[1]
  if (step && !spaces.has(Number(step))) return 'use a spacing step from DESIGN.md'
  const dimension = name.match(/(?:^|:)!?(?:(?:min-|max-)?[wh]|size|basis)-([\d.]+)!?$/)?.[1]
  if (dimension && !spaces.has(Number(dimension)) && (Number(dimension) < 16 || Number(dimension) % 4 !== 0))
    return 'use a spacing step, a large dimension in 16px increments or a named role'
  const size = name.match(/(?:^|:)!?text-(\d*xs|sm|base|lg|\d*xl)(?:\/.*)?!?$/)?.[1]
  if (size && !typeSizes.has(size)) return 'use a text size from DESIGN.md'
  if (/(?:^|:)!?rounded(?:-(?:[trblse]{1,2}|\d*xs|sm|md|lg|\d*xl))?!?$/.test(name)) {
    return 'use square surfaces or rounded-full for circles and pills'
  }
  const variants = name.matchAll(/(?:^|:)(?:max-)?(xs|sm|md|lg|xl|\d+xl)(?=:)/g)
  if ([...variants].some(([, key]) => !breakpoints.has(key)) || /(?:^|:)(?:(?:min|max)-\[|\[@media)/.test(name)) {
    return 'use a named breakpoint'
  }
  const rawProperty = name.match(/(?:^|:)!?\[([\w-]+):/)?.[1]
  if ((arbitrary.test(name) || property.test(rawProperty)) && fixedSize.test(name)) return 'use a token for fixed dimensions'
}

function rawSize(prop, value) {
  if (!property.test(prop) || /^(?:0|0px|0rem)$/.test(value)) return false
  if (/^(?:width|height)$/.test(prop) && /^(?:1|1px)$/.test(value)) return false
  return fixedSize.test(value) || (prop !== 'line-height' && /^-?[\d.]+$/.test(value))
}

export function checkSource(file, source) {
  const errors = []
  const report = (line, message) => errors.push(`${file}:${line}  ${message}`)
  function checkClasses(classes, line) {
    for (const [offset, row] of classes.split('\n').entries()) {
      for (const name of row.split(/\s+/)) {
        const reason = checkUtility(name)
        if (reason) report(line + offset, `${name} — ${reason}`)
      }
    }
  }

  if (file.endsWith('.css')) {
    const sheet = postcss.parse(source, { from: file })
    sheet.walkDecls(decl => {
      if (rawSize(decl.prop, decl.value)) report(decl.source.start.line, `${decl} — use a design token`)
    })
    sheet.walkAtRules('apply', rule => checkClasses(rule.params, rule.source.start.line))
    sheet.walkAtRules('media', rule => {
      for (const [query] of rule.params.matchAll(/\([^()]*width[^()]*\)/g)) {
        if (query.match(/[\d.]+(?:px|rem|em)/g)?.some(size => !widths.has(size))) {
          report(rule.source.start.line, `${query} — use a breakpoint from src/tokens.css`)
        }
      }
    })
  } else {
    // Include utility strings in class helpers and template branches. Only
    // inspect literal React style values, never SVG coordinates or JS math.
    const ast = ts.createSourceFile(file, source, ts.ScriptTarget.Latest, true)
    const line = node => ast.getLineAndCharacterOfPosition(node.getStart(ast)).line + 1
    function visit(node) {
      if (ts.isStringLiteralLike(node) || ts.isTemplateLiteralToken(node)) checkClasses(node.text, line(node))
      if (ts.isJsxAttribute(node) && node.name.getText() === 'style') {
        const style = node.initializer?.expression
        if (style && ts.isObjectLiteralExpression(style)) {
          for (const item of style.properties) {
            if (!ts.isPropertyAssignment(item)) continue
            const prop = item.name.text?.replace(/[A-Z]/g, c => '-' + c.toLowerCase())
            const value = item.initializer
            const literal = ts.isStringLiteralLike(value) ? value.text : value.getText()
            if (rawSize(prop, literal)) report(line(item), `${item.getText()} — use a design token`)
          }
        }
      }
      ts.forEachChild(node, visit)
    }
    visit(ast)
  }
  return errors
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const files = readdirSync(resolve(root, 'src'), { recursive: true })
    .filter(file => /\.(?:[jt]sx?|css)$/.test(file) && !/^(?:test\/|tokens\.css$)|\.(?:test|spec|d)\./.test(file))
  const errors = files.flatMap(file => checkSource('src/' + file, read('src/' + file)))
  if (errors.length) {
    console.error(errors.join('\n'))
    process.exitCode = 1
  } else console.log(`Design tokens checked in ${files.length} files.`)
}
