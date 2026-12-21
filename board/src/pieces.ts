// Piece art: the cburnett set, inlined into the bundle as data URIs.
// License: see board/pieces/LICENSE.md.

import wK from '../pieces/wK.svg';
import wQ from '../pieces/wQ.svg';
import wR from '../pieces/wR.svg';
import wB from '../pieces/wB.svg';
import wN from '../pieces/wN.svg';
import wP from '../pieces/wP.svg';
import bK from '../pieces/bK.svg';
import bQ from '../pieces/bQ.svg';
import bR from '../pieces/bR.svg';
import bB from '../pieces/bB.svg';
import bN from '../pieces/bN.svg';
import bP from '../pieces/bP.svg';

function dataUri(svg: string): string {
  return `data:image/svg+xml;charset=utf-8,${encodeURIComponent(svg)}`;
}

const SVGS: Record<string, string> = { wK, wQ, wR, wB, wN, wP, bK, bQ, bR, bB, bN, bP };

export const PIECE_URLS: Record<string, string> = Object.fromEntries(
  Object.entries(SVGS).map(([name, svg]) => [name, dataUri(svg)]),
);
