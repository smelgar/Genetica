export type PedigreePattern = 'x-recessive' | 'x-dominant' | 'y-holandric';

export interface PedigreeIndividual {
  id: string;
  label: string; // e.g., "I-1"
  generation: 1 | 2 | 3;
  sex: 'M' | 'F';
  affected: boolean;
  x: number;
  y: number;
  expectedGenotype: string;
  note?: string;
}

export interface PedigreePartnership {
  id: string;
  partner1Id: string;
  partner2Id: string;
  childrenIds: string[];
}

export interface PedigreeCase {
  id: string;
  title: string;
  traitName: string;
  correctPattern: PedigreePattern;
  patternLabel: string;
  description: string;
  diagnosticClue: string;
  patternExplanation: string;
  genotypeOptions: string[];
  individuals: PedigreeIndividual[];
  partnerships: PedigreePartnership[];
}

export const PEDIGREE_PATTERN_OPTIONS: Array<{
  id: PedigreePattern;
  label: string;
  shortRule: string;
}> = [
  {
    id: 'x-recessive',
    label: 'Recesivo ligado al cromosoma X',
    shortRule: 'Salta generaciones, predomina en varones y pasa a través de madres portadoras.',
  },
  {
    id: 'x-dominant',
    label: 'Dominante ligado al cromosoma X',
    shortRule: 'No salta generaciones; un padre afectado lo transmite al 100 % de sus hijas y 0 % de sus hijos.',
  },
  {
    id: 'y-holandric',
    label: 'Ligado al cromosoma Y (Holándrico)',
    shortRule: 'Exclusivo de varones; un padre afectado lo transmite al 100 % de sus hijos varones.',
  },
];

export const PEDIGREE_CASES: PedigreeCase[] = [
  {
    id: 'ped-hemofilia',
    title: 'Caso 1 · Coagulopatía familiar',
    traitName: 'Hemofilia A (Alelos Xᴴ / Xʰ)',
    correctPattern: 'x-recessive',
    patternLabel: 'Recesivo ligado al cromosoma X',
    description:
      'Analiza el árbol genealógico de tres generaciones. Observa que los progenitores I-1 y I-2 son fenotípicamente sanos, pero tienen un hijo varón afectado.',
    diagnosticClue:
      'Padres sanos (II-2 y II-3) tienen un hijo varón afectado (III-1), y solo aparecen varones afectados conectados por mujeres sanas portadoras.',
    patternExplanation:
      'Es un patrón recesivo ligado al X: los progenitores sanos I-1/I-2 y II-2/II-3 tienen hijos varones afectados porque las madres (I-2 y II-2) son portadoras heterocigotas (XᴴXʰ). No puede ser dominante (los padres de II-1 y III-1 son sanos) ni ligado al Y (los padres I-1 y II-3 no presentan el rasgo).',
    genotypeOptions: ['XᴴXᴴ', 'XᴴXʰ', 'XʰXʰ', 'XᴴY', 'XʰY'],
    individuals: [
      { id: 'I-1', label: 'I-1', generation: 1, sex: 'M', affected: false, x: 250, y: 58, expectedGenotype: 'XᴴY' },
      { id: 'I-2', label: 'I-2', generation: 1, sex: 'F', affected: false, x: 410, y: 58, expectedGenotype: 'XᴴXʰ', note: 'Portadora obligada' },
      { id: 'II-1', label: 'II-1', generation: 2, sex: 'M', affected: true, x: 160, y: 168, expectedGenotype: 'XʰY' },
      { id: 'II-2', label: 'II-2', generation: 2, sex: 'F', affected: false, x: 320, y: 168, expectedGenotype: 'XᴴXʰ', note: 'Portadora obligada' },
      { id: 'II-3', label: 'II-3', generation: 2, sex: 'M', affected: false, x: 470, y: 168, expectedGenotype: 'XᴴY' },
      { id: 'II-4', label: 'II-4', generation: 2, sex: 'M', affected: false, x: 590, y: 168, expectedGenotype: 'XᴴY' },
      { id: 'III-1', label: 'III-1', generation: 3, sex: 'M', affected: true, x: 325, y: 278, expectedGenotype: 'XʰY' },
      { id: 'III-2', label: 'III-2', generation: 3, sex: 'M', affected: false, x: 465, y: 278, expectedGenotype: 'XᴴY' },
    ],
    partnerships: [
      { id: 'p1', partner1Id: 'I-1', partner2Id: 'I-2', childrenIds: ['II-1', 'II-2', 'II-4'] },
      { id: 'p2', partner1Id: 'II-2', partner2Id: 'II-3', childrenIds: ['III-1', 'III-2'] },
    ],
  },
  {
    id: 'ped-raquitismo',
    title: 'Caso 2 · Trastorno del fosfato óseo',
    traitName: 'Raquitismo hipofosfatémico (Alelos Xᴿ / Xʳ)',
    correctPattern: 'x-dominant',
    patternLabel: 'Dominante ligado al cromosoma X',
    description:
      'Examina la descendencia del varón afectado I-1 y observa qué ocurre con sus hijos varones frente a sus hijas mujeres.',
    diagnosticClue:
      'El padre afectado (I-1) transmite el carácter al 100 % de sus hijas (II-2 y II-4), pero a 0 % de sus hijos varones (II-1 es sano).',
    patternExplanation:
      'Es un patrón dominante ligado al X: el varón I-1 (XᴿY) entrega su Xᴿ a todas sus hijas, que manifiestan el rasgo por dominancia (XᴿXʳ), mientras que entrega su Y a su hijo varón II-1 (XʳY). A su vez, la mujer afectada II-2 (XᴿXʳ) lo transmite a la mitad de sus hijos sin importar el sexo.',
    genotypeOptions: ['XᴿXᴿ', 'XᴿXʳ', 'XʳXʳ', 'XᴿY', 'XʳY'],
    individuals: [
      { id: 'I-1', label: 'I-1', generation: 1, sex: 'M', affected: true, x: 250, y: 58, expectedGenotype: 'XᴿY' },
      { id: 'I-2', label: 'I-2', generation: 1, sex: 'F', affected: false, x: 410, y: 58, expectedGenotype: 'XʳXʳ' },
      { id: 'II-1', label: 'II-1', generation: 2, sex: 'M', affected: false, x: 160, y: 168, expectedGenotype: 'XʳY' },
      { id: 'II-2', label: 'II-2', generation: 2, sex: 'F', affected: true, x: 320, y: 168, expectedGenotype: 'XᴿXʳ' },
      { id: 'II-3', label: 'II-3', generation: 2, sex: 'M', affected: false, x: 470, y: 168, expectedGenotype: 'XʳY' },
      { id: 'II-4', label: 'II-4', generation: 2, sex: 'F', affected: true, x: 590, y: 168, expectedGenotype: 'XᴿXʳ' },
      { id: 'III-1', label: 'III-1', generation: 3, sex: 'M', affected: true, x: 280, y: 278, expectedGenotype: 'XᴿY' },
      { id: 'III-2', label: 'III-2', generation: 3, sex: 'F', affected: false, x: 395, y: 278, expectedGenotype: 'XʳXʳ' },
      { id: 'III-3', label: 'III-3', generation: 3, sex: 'F', affected: true, x: 510, y: 278, expectedGenotype: 'XᴿXʳ' },
    ],
    partnerships: [
      { id: 'p1', partner1Id: 'I-1', partner2Id: 'I-2', childrenIds: ['II-1', 'II-2', 'II-4'] },
      { id: 'p2', partner1Id: 'II-2', partner2Id: 'II-3', childrenIds: ['III-1', 'III-2', 'III-3'] },
    ],
  },
  {
    id: 'ped-holandrico',
    title: 'Caso 3 · Linaje paterno estricto',
    traitName: 'Rasgo holándrico (Alelos Y / Yᴴ)',
    correctPattern: 'y-holandric',
    patternLabel: 'Ligado al cromosoma Y (Holándrico)',
    description:
      'Observa qué individuos presentan el rasgo a lo largo de tres generaciones y compara la descendencia de II-1 frente a II-3.',
    diagnosticClue:
      'Todos los hijos varones de un padre afectado manifiestan el rasgo (II-3, III-3, III-4), mientras ninguna mujer lo expresa ni lo transmite.',
    patternExplanation:
      'Es herencia holándrica (ligada al cromosoma Y): el varón I-1 (XYᴴ) transmite su cromosoma Yᴴ al 100 % de sus hijos varones (II-3), quien a su vez lo transmite a todos sus hijos varones (III-3 y III-4). Ninguna mujer hereda el cromosoma Y.',
    genotypeOptions: ['XX', 'XY', 'XYᴴ'],
    individuals: [
      { id: 'I-1', label: 'I-1', generation: 1, sex: 'M', affected: true, x: 300, y: 58, expectedGenotype: 'XYᴴ' },
      { id: 'I-2', label: 'I-2', generation: 1, sex: 'F', affected: false, x: 460, y: 58, expectedGenotype: 'XX' },
      { id: 'II-1', label: 'II-1', generation: 2, sex: 'F', affected: false, x: 250, y: 168, expectedGenotype: 'XX' },
      { id: 'II-2', label: 'II-2', generation: 2, sex: 'M', affected: false, x: 130, y: 168, expectedGenotype: 'XY' },
      { id: 'II-3', label: 'II-3', generation: 2, sex: 'M', affected: true, x: 480, y: 168, expectedGenotype: 'XYᴴ' },
      { id: 'II-4', label: 'II-4', generation: 2, sex: 'F', affected: false, x: 610, y: 168, expectedGenotype: 'XX' },
      { id: 'III-1', label: 'III-1', generation: 3, sex: 'M', affected: false, x: 140, y: 278, expectedGenotype: 'XY' },
      { id: 'III-2', label: 'III-2', generation: 3, sex: 'F', affected: false, x: 240, y: 278, expectedGenotype: 'XX' },
      { id: 'III-3', label: 'III-3', generation: 3, sex: 'M', affected: true, x: 455, y: 278, expectedGenotype: 'XYᴴ' },
      { id: 'III-4', label: 'III-4', generation: 3, sex: 'M', affected: true, x: 545, y: 278, expectedGenotype: 'XYᴴ' },
      { id: 'III-5', label: 'III-5', generation: 3, sex: 'F', affected: false, x: 635, y: 278, expectedGenotype: 'XX' },
    ],
    partnerships: [
      { id: 'p1', partner1Id: 'I-1', partner2Id: 'I-2', childrenIds: ['II-1', 'II-3'] },
      { id: 'p2', partner1Id: 'II-2', partner2Id: 'II-1', childrenIds: ['III-1', 'III-2'] },
      { id: 'p3', partner1Id: 'II-3', partner2Id: 'II-4', childrenIds: ['III-3', 'III-4', 'III-5'] },
    ],
  },
  {
    id: 'ped-daltonismo',
    title: 'Caso 4 · Mujer afectada en la F1',
    traitName: 'Daltonismo (Alelos Xᴰ / Xᵈ)',
    correctPattern: 'x-recessive',
    patternLabel: 'Recesivo ligado al cromosoma X',
    description:
      'En esta familia aparece una mujer afectada (II-1) casada con un varón sano (II-2). Observa cómo todos sus hijos varones heredan el rasgo mientras su hija es sana.',
    diagnosticClue:
      'Una madre afectada (II-1) con padre sano (II-2) tiene 100 % de hijos varones afectados y 100 % de hijas sanas (portadoras obligadas).',
    patternExplanation:
      'Es herencia recesiva ligada al X: II-1 es homocigota recesiva (XᵈXᵈ) porque heredó Xᵈ de su padre afectado (I-1) y de su madre portadora (I-2). Al casarse con un varón sano (XᴰY), todos los hijos varones heredan Xᵈ de II-1 (100 % afectados) y todas las hijas heredan Xᴰ del padre y Xᵈ de la madre (100 % portadoras sanas).',
    genotypeOptions: ['XᴰXᴰ', 'XᴰXᵈ', 'XᵈXᵈ', 'XᴰY', 'XᵈY'],
    individuals: [
      { id: 'I-1', label: 'I-1', generation: 1, sex: 'M', affected: true, x: 260, y: 58, expectedGenotype: 'XᵈY' },
      { id: 'I-2', label: 'I-2', generation: 1, sex: 'F', affected: false, x: 420, y: 58, expectedGenotype: 'XᴰXᵈ', note: 'Portadora obligada' },
      { id: 'II-1', label: 'II-1', generation: 2, sex: 'F', affected: true, x: 280, y: 168, expectedGenotype: 'XᵈXᵈ' },
      { id: 'II-2', label: 'II-2', generation: 2, sex: 'M', affected: false, x: 440, y: 168, expectedGenotype: 'XᴰY' },
      { id: 'II-3', label: 'II-3', generation: 2, sex: 'M', affected: false, x: 560, y: 168, expectedGenotype: 'XᴰY' },
      { id: 'III-1', label: 'III-1', generation: 3, sex: 'M', affected: true, x: 260, y: 278, expectedGenotype: 'XᵈY' },
      { id: 'III-2', label: 'III-2', generation: 3, sex: 'F', affected: false, x: 360, y: 278, expectedGenotype: 'XᴰXᵈ', note: 'Portadora obligada' },
      { id: 'III-3', label: 'III-3', generation: 3, sex: 'M', affected: true, x: 460, y: 278, expectedGenotype: 'XᵈY' },
    ],
    partnerships: [
      { id: 'p1', partner1Id: 'I-1', partner2Id: 'I-2', childrenIds: ['II-1', 'II-3'] },
      { id: 'p2', partner1Id: 'II-1', partner2Id: 'II-2', childrenIds: ['III-1', 'III-2', 'III-3'] },
    ],
  },
];
