import { act, fireEvent, render, waitFor } from '@testing-library/react';
import { useState } from 'react';
import { describe, expect, it, vi } from 'vitest';

import { LocalStorage } from '../../../utils/localstorage';
import { CatLinkProvider } from '../../../utils/cat.language';

import EditorView from '../../editorView';
import { download } from '../../../utils/files';
import type { openFiles } from '../../../views/default/types';

vi.mock('../../../utils/files', () => ({ download: vi.fn(), upload: vi.fn() }));

const herdMocks = vi.hoisted(() => ({
  fetch_raw: vi.fn()
}));

vi.mock('../../../services/herd', () => herdMocks);

describe('Default', async () => {
  const useOutletContext = vi.fn();

  const editor = <EditorView
    title="Memory model"
    description="Select or edit the model used to evaluate the test."
    record='linux'
    fileOptions={[{text: "x86", value: "blah"}]}
    fileTypes=".litmus"
    openFiles={{"x86": {content: "blah", modified: false, loading: false, modifiedFromOriginal: false, readOnly: false}}}
    setOpenFiles = {() => null}
    selectedFile = "x86"
    setSelectedFile = {() => null}
    localStorageKey = "openCats"
    handleError = {() => null}
    language="cat"
    disabled={false}
    displayFileOptions={false}
  />

  function StatefulEditor({ record, handleError }: { record: string; handleError: (message: string) => void }) {
    const [openFiles, setOpenFiles] = useState<openFiles>({
      'current.litmus': { content: 'current', modified: false, loading: false, modifiedFromOriginal: false, readOnly: false },
    });
    return <>
      <EditorView
        title="Litmus test"
        description="Test input"
        record={record}
        fileOptions={[{ text: 'other.litmus', value: 'other.litmus' }]}
        fileTypes=".litmus"
        openFiles={openFiles}
        setOpenFiles={setOpenFiles}
        selectedFile="current.litmus"
        setSelectedFile={() => undefined}
        localStorageKey="openLitmuses"
        handleError={handleError}
        language="litmus"
        disabled={false}
        displayFileOptions={true}
      />
      <output data-testid="open-files">{JSON.stringify(openFiles)}</output>
    </>;
  }

  it('renders correctly', async () => {
    const component = render(editor)
    expect(component).toBeTruthy();

    if (component !== undefined) {
      expect(component.baseElement.outerHTML).toContain('x86')
    }
  });


  it('download and upload buttons render correctly', async () => {
    useOutletContext.mockReturnValue('default');

    // Set the selected record to x86
    LocalStorage.setItem('selectedRecord', 'x86');

    // render component
    const component = render(editor);
    const uploadCat = await component.findByTestId('upload-file');
    const downloadCat = await component.findByTestId('download-file');
    await waitFor(() => {
      const input = uploadCat.querySelector('input[type="file"]');
      expect(input?.getAttribute('accept')).toBe('.litmus');
    });
    fireEvent.click(downloadCat);
    expect(download).toHaveBeenCalledWith('x86', 'blah');
  });

  it('loads include links relative to nested cat files', async () => {
    herdMocks.fetch_raw.mockResolvedValue('include contents');

    render(<EditorView
      title="Memory model"
      description="Select or edit the model used to evaluate the test."
      record='aarch64'
      fileOptions={[]}
      fileTypes=".cat"
      openFiles={{"cats/ArmARM-M.a/aarch64.cat": {content: "include \"aarch64hwreqs.cat\"", modified: false, loading: false, modifiedFromOriginal: false, readOnly: false}}}
      setOpenFiles = {() => null}
      selectedFile = "cats/ArmARM-M.a/aarch64.cat"
      setSelectedFile = {() => null}
      localStorageKey = "openCats"
      handleError = {() => null}
      language="cat"
      disabled={false}
      displayFileOptions={false}
    />);

    CatLinkProvider.instance!.linkOpener('aarch64hwreqs.cat');

    expect(herdMocks.fetch_raw).toHaveBeenCalledWith('weblib/ArmARM-M.a/aarch64hwreqs.cat');
  });

  it('does not commit a late file-selector download after the record changes', async () => {
    let resolveDownload!: (value: string) => void;
    herdMocks.fetch_raw.mockImplementation(() => new Promise<string>((resolve) => { resolveDownload = resolve; }));
    const handleError = vi.fn();
    const component = render(<StatefulEditor record="aarch64" handleError={handleError} />);

    fireEvent.click(component.getByRole('button', { name: /Open File/ }));
    fireEvent.click(component.getByRole('menuitem', { name: 'other.litmus' }));
    await waitFor(() => expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64/other.litmus'));

    component.rerender(<StatefulEditor record="x86" handleError={handleError} />);
    await act(async () => {
      resolveDownload('late aarch64 file');
      await Promise.resolve();
    });

    expect(component.getByTestId('open-files').textContent).not.toContain('late aarch64 file');
    expect(handleError).not.toHaveBeenCalled();
  });

  it('does not report a late file-selector download rejection after the record changes', async () => {
    let rejectDownload!: (reason: Error) => void;
    herdMocks.fetch_raw.mockImplementation(() => new Promise<string>((_resolve, reject) => { rejectDownload = reject; }));
    const handleError = vi.fn();
    const component = render(<StatefulEditor record="aarch64" handleError={handleError} />);

    fireEvent.click(component.getByRole('button', { name: /Open File/ }));
    fireEvent.click(component.getByRole('menuitem', { name: 'other.litmus' }));
    await waitFor(() => expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64/other.litmus'));

    component.rerender(<StatefulEditor record="x86" handleError={handleError} />);
    await act(async () => {
      rejectDownload(new Error('old request failed'));
      await Promise.resolve();
    });

    expect(handleError).not.toHaveBeenCalled();
    expect(component.getByTestId('open-files').textContent).not.toContain('old request failed');
  });
})
