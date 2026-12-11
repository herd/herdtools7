import { Navigation, Header, Footer, Disclaimer, edition } from '@herd/site';

import { HistoryProvider } from '../../providers/history';
import { InterfaceProvider } from '../../providers/interface';
import { ThemeProvider, useTheme } from '../../providers/theme';

import Default from '../../views/default';

import './index.scss';

function AppContent() {
  const { appTheme } = useTheme();

  return (
    <InterfaceProvider>
      <div className="herd-app u-display-flex u-flex-column" data-theme={appTheme} data-edition={edition}>
        <div className="herd-skip-navigation u-margin-0 u-padding-0 u-position-relative" role="navigation" aria-label="skip navigation">
          <a href="#content">Skip to Content (Press Enter)</a>
        </div>
        <div className="herd-navigation-wrapper u-layer-16 u-position-sticky">
          <Navigation />
        </div>
        <div className="herd-header-wrapper">
          <Header />
        </div>
        <main id="content" tabIndex={-1} className="herd-content-wrapper u-flex-auto u-position-relative">
          <HistoryProvider>
            <Default />
          </HistoryProvider>
        </main>
        <aside className="herd-information u-flex-grow-0" aria-label="License disclaimer">
          <div className="herd-disclaimer">
            <Disclaimer />
          </div>
        </aside>
        <div id="footer" className="herd-footer-wrapper">
          <Footer />
        </div>
      </div>
    </InterfaceProvider>
  )
}

function App() {
  return (
    <ThemeProvider>
      <AppContent />
    </ThemeProvider>
  );
}

export default App
