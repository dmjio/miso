import {
  LynxTemplateResourceFetcher,
  LynxMediaResourceFetcher,
  LynxGenericResourceFetcher,
  LynxView,
} from '@lynx/lynx';

import { TemplateResourceFetcher } from '../provider/TemplateResourceFetcher';
import { MediaResourceFetcher } from '../provider/MediaResourceFetcher';
import { GenericResourceFetcher } from '../provider/GenericResourceFetcher';

// Thin host: one LynxView rendering the same main.lynx.bundle as the Android and
// iOS hosts, read from resources/rawfile by TemplateResourceFetcher.
@Entry
@Component
struct Index {
  templateResourceFetcher: LynxTemplateResourceFetcher = new TemplateResourceFetcher();
  mediaResourceFetcher: LynxMediaResourceFetcher = new MediaResourceFetcher();
  genericResourceFetcher: LynxGenericResourceFetcher = new GenericResourceFetcher();
  private url: string = 'main.lynx.bundle';

  build() {
    Column() {
      LynxView({
        templateResourceFetcher: this.templateResourceFetcher,
        mediaResourceFetcher: this.mediaResourceFetcher,
        genericResourceFetcher: this.genericResourceFetcher,
        url: this.url,
      }).width('100%').height('100%');
    }
    .size({ width: '100%', height: '100%' })
  }
}
