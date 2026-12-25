import { render } from '@testing-library/react';
import { expect, it, vi } from 'vitest';

import TabEditor from '../tabEditor';

it('renders correctly', async () => {
  const component = render( <TabEditor selectedRecord='' openFiles={{'testTab': {content: 'testContents', modified: false, loading: false, modifiedFromOriginal: false, readOnly: false}, 'TAB2': {content: 'TAB2Stuff', modified: true, loading: false, modifiedFromOriginal: false, readOnly: false}}} language="cat" selectedFile='testTab' setSelectedFile={(() => null)} onFileChange={() => null} onTabClose={vi.fn()} hasFileSelector={false} />);

  expect(component).toBeTruthy();

  if (component !== undefined) {
    expect(component.baseElement.outerHTML).toContain('testTab')
  }
});

it('renders a file-load error in place of the editor', () => {
  const component = render(
    <TabEditor
      selectedRecord="aarch64"
      openFiles={{
        'tests/missing.litmus': {
          content: '', error: 'Failed to load file tests/missing.litmus: HTTP 404',
          modified: false, loading: false, modifiedFromOriginal: false, readOnly: false,
        },
      }}
      language="litmus"
      selectedFile="tests/missing.litmus"
      setSelectedFile={() => null}
      onFileChange={() => null}
      onTabClose={vi.fn()}
      hasFileSelector={false}
    />,
  );

  expect(component.getByRole('alert').textContent).toContain('Failed to load file tests/missing.litmus: HTTP 404');
});
