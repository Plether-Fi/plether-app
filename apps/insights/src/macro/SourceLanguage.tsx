import { useMessages } from '../i18n/macro'

// Published prose is only available in English. Its lang and dir belong to
// the original content, while this visible notice uses the reader's locale.
export function SourceLanguage() {
  const { t, locale } = useMessages()
  return locale === 'en' ? null : <span className="md-label md-original">{t('macro.sourceEnglish')}</span>
}
