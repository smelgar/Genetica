export type InheritancePattern =
  | 'x-recessive'
  | 'x-dominant'
  | 'x-codominant'
  | 'y-holandric';

export interface AlleleOption {
  id: string;
  chromosome: 'X' | 'Y';
  superscript: string;
  label: string; // e.g. "Xᴰ"
  shortName: string;
  isAffected: boolean;
  isCarrierCapable?: boolean;
}

export interface TraitDefinition {
  id: string;
  name: string;
  organism: string;
  pattern: InheritancePattern;
  patternLabel: string;
  summary: string;
  biologicalNote: string;
  dominantSymbol: string;
  recessiveSymbol: string;
  alleles: {
    xNormal: AlleleOption;
    xVariant: AlleleOption;
    yNormal: AlleleOption;
    yVariant?: AlleleOption;
  };
  motherOptions: Array<{
    id: string;
    gametes: [AlleleOption, AlleleOption];
    genotype: string;
    phenotype: string;
    status: 'normal' | 'carrier' | 'affected' | 'mosaic';
  }>;
  fatherOptions: Array<{
    id: string;
    gametes: [AlleleOption, AlleleOption];
    genotype: string;
    phenotype: string;
    status: 'normal' | 'affected';
  }>;
}

export interface OffspringOutcome {
  id: string;
  motherGamete: AlleleOption;
  fatherGamete: AlleleOption;
  genotype: string;
  sex: 'Hembra (XX)' | 'Macho (XY)';
  sexShort: 'Hembra' | 'Macho';
  phenotype: string;
  status: 'normal' | 'carrier' | 'affected' | 'mosaic';
  probability: number; // 0.25 per Punnett cell
}

export const TRAITS: TraitDefinition[] = [
  {
    id: 'daltonismo',
    name: 'Daltonismo (Discromatopsia rojo-verde)',
    organism: 'Homo sapiens',
    pattern: 'x-recessive',
    patternLabel: 'Recesivo ligado al cromosoma X',
    summary:
      'Alteración en los fotorreceptores de la retina (conos) causada por un alelo recesivo situado en la región diferencial del cromosoma X.',
    biologicalNote:
      'Los varones (XY) son hemicigóticos: basta una sola copia del alelo Xᵈ para manifestar el daltonismo. Las mujeres (XX) necesitan dos copias (XᵈXᵈ) para manifestarlo; si son heterocigotas (XᴰXᵈ), tienen visión normal pero son portadoras.',
    dominantSymbol: 'Xᴰ',
    recessiveSymbol: 'Xᵈ',
    alleles: {
      xNormal: {
        id: 'XD',
        chromosome: 'X',
        superscript: 'D',
        label: 'Xᴰ',
        shortName: 'Visión normal (dominante)',
        isAffected: false,
      },
      xVariant: {
        id: 'Xd',
        chromosome: 'X',
        superscript: 'd',
        label: 'Xᵈ',
        shortName: 'Daltonismo (recesivo)',
        isAffected: true,
      },
      yNormal: {
        id: 'Y',
        chromosome: 'Y',
        superscript: '',
        label: 'Y',
        shortName: 'Sin locus para el carácter',
        isAffected: false,
      },
    },
    motherOptions: [
      {
        id: 'XDXD',
        gametes: [
          { id: 'XD', chromosome: 'X', superscript: 'D', label: 'Xᴰ', shortName: 'Normal', isAffected: false },
          { id: 'XD', chromosome: 'X', superscript: 'D', label: 'Xᴰ', shortName: 'Normal', isAffected: false },
        ],
        genotype: 'XᴰXᴰ',
        phenotype: 'Mujer con visión normal (homocigota)',
        status: 'normal',
      },
      {
        id: 'XDXd',
        gametes: [
          { id: 'XD', chromosome: 'X', superscript: 'D', label: 'Xᴰ', shortName: 'Normal', isAffected: false },
          { id: 'Xd', chromosome: 'X', superscript: 'd', label: 'Xᵈ', shortName: 'Daltonismo', isAffected: true },
        ],
        genotype: 'XᴰXᵈ',
        phenotype: 'Mujer portadora sana (heterocigota)',
        status: 'carrier',
      },
      {
        id: 'XdXd',
        gametes: [
          { id: 'Xd', chromosome: 'X', superscript: 'd', label: 'Xᵈ', shortName: 'Daltonismo', isAffected: true },
          { id: 'Xd', chromosome: 'X', superscript: 'd', label: 'Xᵈ', shortName: 'Daltonismo', isAffected: true },
        ],
        genotype: 'XᵈXᵈ',
        phenotype: 'Mujer daltónica (homocigota recesiva)',
        status: 'affected',
      },
    ],
    fatherOptions: [
      {
        id: 'XDY',
        gametes: [
          { id: 'XD', chromosome: 'X', superscript: 'D', label: 'Xᴰ', shortName: 'Normal', isAffected: false },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XᴰY',
        phenotype: 'Varón con visión normal',
        status: 'normal',
      },
      {
        id: 'XdY',
        gametes: [
          { id: 'Xd', chromosome: 'X', superscript: 'd', label: 'Xᵈ', shortName: 'Daltonismo', isAffected: true },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XᵈY',
        phenotype: 'Varón daltónico (hemicigótico)',
        status: 'affected',
      },
    ],
  },
  {
    id: 'hemofilia',
    name: 'Hemofilia A (Factor VIII)',
    organism: 'Homo sapiens',
    pattern: 'x-recessive',
    patternLabel: 'Recesivo ligado al cromosoma X',
    summary:
      'Déficit del factor VIII de coagulación sanguínea codificado por el gen F8 en el cromosoma X.',
    biologicalNote:
      'Un varón con hemofilia (XʰY) nunca transmite el alelo a sus hijos varones (a quienes da el cromosoma Y), pero lo transmite al 100 % de sus hijas, convirtiéndolas al menos en portadoras.',
    dominantSymbol: 'Xᴴ',
    recessiveSymbol: 'Xʰ',
    alleles: {
      xNormal: {
        id: 'XH',
        chromosome: 'X',
        superscript: 'H',
        label: 'Xᴴ',
        shortName: 'Coagulación normal',
        isAffected: false,
      },
      xVariant: {
        id: 'Xh',
        chromosome: 'X',
        superscript: 'h',
        label: 'Xʰ',
        shortName: 'Hemofilia A (recesivo)',
        isAffected: true,
      },
      yNormal: {
        id: 'Y',
        chromosome: 'Y',
        superscript: '',
        label: 'Y',
        shortName: 'Sin locus F8',
        isAffected: false,
      },
    },
    motherOptions: [
      {
        id: 'XHXH',
        gametes: [
          { id: 'XH', chromosome: 'X', superscript: 'H', label: 'Xᴴ', shortName: 'Normal', isAffected: false },
          { id: 'XH', chromosome: 'X', superscript: 'H', label: 'Xᴴ', shortName: 'Normal', isAffected: false },
        ],
        genotype: 'XᴴXᴴ',
        phenotype: 'Mujer sana no portadora',
        status: 'normal',
      },
      {
        id: 'XHXh',
        gametes: [
          { id: 'XH', chromosome: 'X', superscript: 'H', label: 'Xᴴ', shortName: 'Normal', isAffected: false },
          { id: 'Xh', chromosome: 'X', superscript: 'h', label: 'Xʰ', shortName: 'Hemofilia', isAffected: true },
        ],
        genotype: 'XᴴXʰ',
        phenotype: 'Mujer portadora sana',
        status: 'carrier',
      },
      {
        id: 'XhXh',
        gametes: [
          { id: 'Xh', chromosome: 'X', superscript: 'h', label: 'Xʰ', shortName: 'Hemofilia', isAffected: true },
          { id: 'Xh', chromosome: 'X', superscript: 'h', label: 'Xʰ', shortName: 'Hemofilia', isAffected: true },
        ],
        genotype: 'XʰXʰ',
        phenotype: 'Mujer con hemofilia',
        status: 'affected',
      },
    ],
    fatherOptions: [
      {
        id: 'XHY',
        gametes: [
          { id: 'XH', chromosome: 'X', superscript: 'H', label: 'Xᴴ', shortName: 'Normal', isAffected: false },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XᴴY',
        phenotype: 'Varón sano',
        status: 'normal',
      },
      {
        id: 'XhY',
        gametes: [
          { id: 'Xh', chromosome: 'X', superscript: 'h', label: 'Xʰ', shortName: 'Hemofilia', isAffected: true },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XʰY',
        phenotype: 'Varón con hemofilia',
        status: 'affected',
      },
    ],
  },
  {
    id: 'drosophila',
    name: 'Color de ojos en Drosophila melanogaster',
    organism: 'Drosophila melanogaster',
    pattern: 'x-recessive',
    patternLabel: 'Recesivo ligado al cromosoma X',
    summary:
      'El experimento clásico de Thomas H. Morgan (1910): el alelo silvestre produce ojos rojos (Xᴿ) y es dominante sobre el alelo mutante de ojos blancos (Xʷ).',
    biologicalNote:
      'Al cruzar una hembra de ojos blancos (XʷXʷ) con un macho de ojos rojos (XᴿY), se observa herencia cruzada: todas las hembras salen de ojos rojos (XᴿXʷ) y todos los machos salen de ojos blancos (XʷY).',
    dominantSymbol: 'Xᴿ',
    recessiveSymbol: 'Xʷ',
    alleles: {
      xNormal: {
        id: 'XR',
        chromosome: 'X',
        superscript: 'R',
        label: 'Xᴿ',
        shortName: 'Ojos rojos (silvestre)',
        isAffected: false,
      },
      xVariant: {
        id: 'Xw',
        chromosome: 'X',
        superscript: 'w',
        label: 'Xʷ',
        shortName: 'Ojos blancos (mutante)',
        isAffected: true,
      },
      yNormal: {
        id: 'Y',
        chromosome: 'Y',
        superscript: '',
        label: 'Y',
        shortName: 'Sin locus white',
        isAffected: false,
      },
    },
    motherOptions: [
      {
        id: 'XRXR',
        gametes: [
          { id: 'XR', chromosome: 'X', superscript: 'R', label: 'Xᴿ', shortName: 'Ojos rojos', isAffected: false },
          { id: 'XR', chromosome: 'X', superscript: 'R', label: 'Xᴿ', shortName: 'Ojos rojos', isAffected: false },
        ],
        genotype: 'XᴿXᴿ',
        phenotype: 'Hembra de ojos rojos (homocigota)',
        status: 'normal',
      },
      {
        id: 'XRXw',
        gametes: [
          { id: 'XR', chromosome: 'X', superscript: 'R', label: 'Xᴿ', shortName: 'Ojos rojos', isAffected: false },
          { id: 'Xw', chromosome: 'X', superscript: 'w', label: 'Xʷ', shortName: 'Ojos blancos', isAffected: true },
        ],
        genotype: 'XᴿXʷ',
        phenotype: 'Hembra de ojos rojos (portadora)',
        status: 'carrier',
      },
      {
        id: 'XwXw',
        gametes: [
          { id: 'Xw', chromosome: 'X', superscript: 'w', label: 'Xʷ', shortName: 'Ojos blancos', isAffected: true },
          { id: 'Xw', chromosome: 'X', superscript: 'w', label: 'Xʷ', shortName: 'Ojos blancos', isAffected: true },
        ],
        genotype: 'XʷXʷ',
        phenotype: 'Hembra de ojos blancos',
        status: 'affected',
      },
    ],
    fatherOptions: [
      {
        id: 'XRY',
        gametes: [
          { id: 'XR', chromosome: 'X', superscript: 'R', label: 'Xᴿ', shortName: 'Ojos rojos', isAffected: false },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XᴿY',
        phenotype: 'Macho de ojos rojos',
        status: 'normal',
      },
      {
        id: 'XwY',
        gametes: [
          { id: 'Xw', chromosome: 'X', superscript: 'w', label: 'Xʷ', shortName: 'Ojos blancos', isAffected: true },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XʷY',
        phenotype: 'Macho de ojos blancos',
        status: 'affected',
      },
    ],
  },
  {
    id: 'raquitismo',
    name: 'Raquitismo hipofosfatémico',
    organism: 'Homo sapiens',
    pattern: 'x-dominant',
    patternLabel: 'Dominante ligado al cromosoma X',
    summary:
      'Trastorno metabólico del fosfato causado por un alelo dominante (Xᴿ) situado en el cromosoma X; no existen portadores asintomáticos.',
    biologicalNote:
      'Regla diagnóstica clave: un padre afectado (XᴿY) transmite el carácter dominante al 100 % de sus hijas, pero a 0 % de sus hijos varones. Además, suele ser más frecuente en mujeres porque poseen dos cromosomas X.',
    dominantSymbol: 'Xᴿ',
    recessiveSymbol: 'Xʳ',
    alleles: {
      xNormal: {
        id: 'Xr',
        chromosome: 'X',
        superscript: 'r',
        label: 'Xʳ',
        shortName: 'Sano (recesivo)',
        isAffected: false,
      },
      xVariant: {
        id: 'XR',
        chromosome: 'X',
        superscript: 'R',
        label: 'Xᴿ',
        shortName: 'Raquitismo (dominante)',
        isAffected: true,
      },
      yNormal: {
        id: 'Y',
        chromosome: 'Y',
        superscript: '',
        label: 'Y',
        shortName: 'Sin locus PHEX',
        isAffected: false,
      },
    },
    motherOptions: [
      {
        id: 'XrXr',
        gametes: [
          { id: 'Xr', chromosome: 'X', superscript: 'r', label: 'Xʳ', shortName: 'Sano', isAffected: false },
          { id: 'Xr', chromosome: 'X', superscript: 'r', label: 'Xʳ', shortName: 'Sano', isAffected: false },
        ],
        genotype: 'XʳXʳ',
        phenotype: 'Mujer sana (homocigota recesiva)',
        status: 'normal',
      },
      {
        id: 'XRXr',
        gametes: [
          { id: 'XR', chromosome: 'X', superscript: 'R', label: 'Xᴿ', shortName: 'Raquitismo', isAffected: true },
          { id: 'Xr', chromosome: 'X', superscript: 'r', label: 'Xʳ', shortName: 'Sano', isAffected: false },
        ],
        genotype: 'XᴿXʳ',
        phenotype: 'Mujer afectada (heterocigota)',
        status: 'affected',
      },
      {
        id: 'XRXR',
        gametes: [
          { id: 'XR', chromosome: 'X', superscript: 'R', label: 'Xᴿ', shortName: 'Raquitismo', isAffected: true },
          { id: 'XR', chromosome: 'X', superscript: 'R', label: 'Xᴿ', shortName: 'Raquitismo', isAffected: true },
        ],
        genotype: 'XᴿXᴿ',
        phenotype: 'Mujer afectada (homocigota dominante)',
        status: 'affected',
      },
    ],
    fatherOptions: [
      {
        id: 'XrY',
        gametes: [
          { id: 'Xr', chromosome: 'X', superscript: 'r', label: 'Xʳ', shortName: 'Sano', isAffected: false },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XʳY',
        phenotype: 'Varón sano',
        status: 'normal',
      },
      {
        id: 'XRY',
        gametes: [
          { id: 'XR', chromosome: 'X', superscript: 'R', label: 'Xᴿ', shortName: 'Raquitismo', isAffected: true },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XᴿY',
        phenotype: 'Varón afectado',
        status: 'affected',
      },
    ],
  },
  {
    id: 'carey',
    name: 'Pelaje carey / calicó en gatos',
    organism: 'Felis catus',
    pattern: 'x-codominant',
    patternLabel: 'Codominancia e inactivación del X',
    summary:
      'El gen del pigmento naranja (Xᴼ) y negro (Xᴺ) reside en el cromosoma X. En hembras heterocigotas (XᴺXᴼ), la inactivación aleatoria de un X en cada célula (corpúsculo de Barr) crea parches negros y naranjas.',
    biologicalNote:
      'Por esta razón biológica, casi todos los gatos carey o calicó son hembras (XᴺXᴼ). Un macho normal solo tiene un cromosoma X, por lo que únicamente puede ser negro (XᴺY) o naranja (XᴼY).',
    dominantSymbol: 'Xᴺ',
    recessiveSymbol: 'Xᴼ',
    alleles: {
      xNormal: {
        id: 'XN',
        chromosome: 'X',
        superscript: 'N',
        label: 'Xᴺ',
        shortName: 'Pelaje negro',
        isAffected: false,
      },
      xVariant: {
        id: 'XO',
        chromosome: 'X',
        superscript: 'O',
        label: 'Xᴼ',
        shortName: 'Pelaje naranja',
        isAffected: true,
      },
      yNormal: {
        id: 'Y',
        chromosome: 'Y',
        superscript: '',
        label: 'Y',
        shortName: 'Sin gen de color',
        isAffected: false,
      },
    },
    motherOptions: [
      {
        id: 'XNXN',
        gametes: [
          { id: 'XN', chromosome: 'X', superscript: 'N', label: 'Xᴺ', shortName: 'Negro', isAffected: false },
          { id: 'XN', chromosome: 'X', superscript: 'N', label: 'Xᴺ', shortName: 'Negro', isAffected: false },
        ],
        genotype: 'XᴺXᴺ',
        phenotype: 'Gata negra',
        status: 'normal',
      },
      {
        id: 'XNXO',
        gametes: [
          { id: 'XN', chromosome: 'X', superscript: 'N', label: 'Xᴺ', shortName: 'Negro', isAffected: false },
          { id: 'XO', chromosome: 'X', superscript: 'O', label: 'Xᴼ', shortName: 'Naranja', isAffected: true },
        ],
        genotype: 'XᴺXᴼ',
        phenotype: 'Gata carey (mosaico negro y naranja)',
        status: 'mosaic',
      },
      {
        id: 'XOXO',
        gametes: [
          { id: 'XO', chromosome: 'X', superscript: 'O', label: 'Xᴼ', shortName: 'Naranja', isAffected: true },
          { id: 'XO', chromosome: 'X', superscript: 'O', label: 'Xᴼ', shortName: 'Naranja', isAffected: true },
        ],
        genotype: 'XᴼXᴼ',
        phenotype: 'Gata naranja',
        status: 'affected',
      },
    ],
    fatherOptions: [
      {
        id: 'XNY',
        gametes: [
          { id: 'XN', chromosome: 'X', superscript: 'N', label: 'Xᴺ', shortName: 'Negro', isAffected: false },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XᴺY',
        phenotype: 'Gato macho negro',
        status: 'normal',
      },
      {
        id: 'XOY',
        gametes: [
          { id: 'XO', chromosome: 'X', superscript: 'O', label: 'Xᴼ', shortName: 'Naranja', isAffected: true },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Sin locus', isAffected: false },
        ],
        genotype: 'XᴼY',
        phenotype: 'Gato macho naranja',
        status: 'affected',
      },
    ],
  },
  {
    id: 'holandrico',
    name: 'Herencia holándrica (Región SRY / Ligado al Y)',
    organism: 'Homo sapiens',
    pattern: 'y-holandric',
    patternLabel: 'Ligado exclusivamente al cromosoma Y',
    summary:
      'Caracteres codificados en la región diferencial del cromosoma Y. Solo pueden ser heredados y manifestados por individuos XY.',
    biologicalNote:
      'Patrón inconfundible en árboles genealógicos: la transmisión ocurre exclusivamente de padre a todos sus hijos varones (100 %). Ninguna mujer hereda ni transmite el carácter.',
    dominantSymbol: 'Yᴴ',
    recessiveSymbol: 'Y',
    alleles: {
      xNormal: {
        id: 'X',
        chromosome: 'X',
        superscript: '',
        label: 'X',
        shortName: 'Sin locus Y',
        isAffected: false,
      },
      xVariant: {
        id: 'X',
        chromosome: 'X',
        superscript: '',
        label: 'X',
        shortName: 'Sin locus Y',
        isAffected: false,
      },
      yNormal: {
        id: 'Y',
        chromosome: 'Y',
        superscript: '',
        label: 'Y',
        shortName: 'Alelo estándar',
        isAffected: false,
      },
      yVariant: {
        id: 'YH',
        chromosome: 'Y',
        superscript: 'H',
        label: 'Yᴴ',
        shortName: 'Rasgo holándrico',
        isAffected: true,
      },
    },
    motherOptions: [
      {
        id: 'XX',
        gametes: [
          { id: 'X', chromosome: 'X', superscript: '', label: 'X', shortName: 'Sin locus Y', isAffected: false },
          { id: 'X', chromosome: 'X', superscript: '', label: 'X', shortName: 'Sin locus Y', isAffected: false },
        ],
        genotype: 'XX',
        phenotype: 'Mujer (no porta ni expresa genes del Y)',
        status: 'normal',
      },
    ],
    fatherOptions: [
      {
        id: 'XY',
        gametes: [
          { id: 'X', chromosome: 'X', superscript: '', label: 'X', shortName: 'Sin locus Y', isAffected: false },
          { id: 'Y', chromosome: 'Y', superscript: '', label: 'Y', shortName: 'Estándar', isAffected: false },
        ],
        genotype: 'XY',
        phenotype: 'Varón sin el rasgo holándrico',
        status: 'normal',
      },
      {
        id: 'XYH',
        gametes: [
          { id: 'X', chromosome: 'X', superscript: '', label: 'X', shortName: 'Sin locus Y', isAffected: false },
          { id: 'YH', chromosome: 'Y', superscript: 'H', label: 'Yᴴ', shortName: 'Rasgo holándrico', isAffected: true },
        ],
        genotype: 'XYᴴ',
        phenotype: 'Varón con el rasgo ligado al Y',
        status: 'affected',
      },
    ],
  },
];

function formatGenotype(g1: AlleleOption, g2: AlleleOption): string {
  // Always put X before Y; for XX put dominant/normal first unless both variant
  if (g1.chromosome === 'Y' && g2.chromosome === 'X') {
    return `${g2.label}${g1.label}`;
  }
  if (g1.chromosome === 'X' && g2.chromosome === 'Y') {
    return `${g1.label}${g2.label}`;
  }
  // Both X: sort so non-affected or dominant comes first
  const order = (a: AlleleOption) => {
    if (a.id === 'XR' || a.id === 'XD' || a.id === 'XH' || a.id === 'XN') return 0;
    if (a.id === 'Xr') return 1;
    return 2;
  };
  const pair = [g1, g2].sort((a, b) => order(a) - order(b));
  return `${pair[0].label}${pair[1].label}`;
}

export function evaluateOutcome(
  trait: TraitDefinition,
  motherGamete: AlleleOption,
  fatherGamete: AlleleOption,
  cellIndex: number
): OffspringOutcome {
  const isMale = fatherGamete.chromosome === 'Y';
  const genotype = formatGenotype(motherGamete, fatherGamete);
  const sex = isMale ? 'Macho (XY)' : 'Hembra (XX)';
  const sexShort = isMale ? 'Macho' : 'Hembra';

  let phenotype = '';
  let status: OffspringOutcome['status'] = 'normal';

  if (trait.pattern === 'y-holandric') {
    if (!isMale) {
      phenotype = 'Mujer (no hereda el cromosoma Y)';
      status = 'normal';
    } else if (fatherGamete.isAffected) {
      phenotype = 'Varón con el rasgo holándrico';
      status = 'affected';
    } else {
      phenotype = 'Varón sin el rasgo';
      status = 'normal';
    }
  } else if (trait.pattern === 'x-recessive') {
    const affectedCount = (motherGamete.isAffected ? 1 : 0) + (fatherGamete.isAffected ? 1 : 0);
    if (isMale) {
      if (affectedCount === 1) {
        phenotype =
          trait.id === 'drosophila'
            ? 'Macho de ojos blancos'
            : trait.id === 'daltonismo'
              ? 'Varón daltónico'
              : 'Varón con hemofilia';
        status = 'affected';
      } else {
        phenotype =
          trait.id === 'drosophila'
            ? 'Macho de ojos rojos'
            : trait.id === 'daltonismo'
              ? 'Varón con visión normal'
              : 'Varón sano';
        status = 'normal';
      }
    } else {
      if (affectedCount === 2) {
        phenotype =
          trait.id === 'drosophila'
            ? 'Hembra de ojos blancos'
            : trait.id === 'daltonismo'
              ? 'Mujer daltónica'
              : 'Mujer con hemofilia';
        status = 'affected';
      } else if (affectedCount === 1) {
        phenotype =
          trait.id === 'drosophila'
            ? 'Hembra de ojos rojos (portadora)'
            : 'Mujer portadora sana';
        status = 'carrier';
      } else {
        phenotype =
          trait.id === 'drosophila'
            ? 'Hembra de ojos rojos'
            : 'Mujer sana no portadora';
        status = 'normal';
      }
    }
  } else if (trait.pattern === 'x-dominant') {
    const affectedCount = (motherGamete.isAffected ? 1 : 0) + (fatherGamete.isAffected ? 1 : 0);
    if (affectedCount > 0) {
      phenotype = isMale ? 'Varón afectado' : 'Mujer afectada';
      status = 'affected';
    } else {
      phenotype = isMale ? 'Varón sano' : 'Mujer sana';
      status = 'normal';
    }
  } else if (trait.pattern === 'x-codominant') {
    if (isMale) {
      if (motherGamete.id === 'XO') {
        phenotype = 'Gato macho naranja';
        status = 'affected';
      } else {
        phenotype = 'Gato macho negro';
        status = 'normal';
      }
    } else {
      const hasBlack = motherGamete.id === 'XN' || fatherGamete.id === 'XN';
      const hasOrange = motherGamete.id === 'XO' || fatherGamete.id === 'XO';
      if (hasBlack && hasOrange) {
        phenotype = 'Gata carey (negro + naranja)';
        status = 'mosaic';
      } else if (hasOrange) {
        phenotype = 'Gata naranja';
        status = 'affected';
      } else {
        phenotype = 'Gata negra';
        status = 'normal';
      }
    }
  }

  return {
    id: `cell-${cellIndex}-${genotype}`,
    motherGamete,
    fatherGamete,
    genotype,
    sex,
    sexShort,
    phenotype,
    status,
    probability: 0.25,
  };
}

export function computeCrossSummary(outcomes: OffspringOutcome[]) {
  const total = outcomes.length;
  const affectedAll = outcomes.filter((o) => o.status === 'affected').length;
  const carrierAll = outcomes.filter((o) => o.status === 'carrier').length;
  const mosaicAll = outcomes.filter((o) => o.status === 'mosaic').length;
  const normalAll = outcomes.filter((o) => o.status === 'normal').length;

  const males = outcomes.filter((o) => o.sexShort === 'Macho');
  const females = outcomes.filter((o) => o.sexShort === 'Hembra');

  const affectedMales = males.filter((o) => o.status === 'affected').length;
  const affectedFemales = females.filter((o) => o.status === 'affected').length;
  const carrierFemales = females.filter((o) => o.status === 'carrier').length;
  const mosaicFemales = females.filter((o) => o.status === 'mosaic').length;

  return {
    total,
    affectedPct: Math.round((affectedAll / total) * 100),
    carrierPct: Math.round((carrierAll / total) * 100),
    mosaicPct: Math.round((mosaicAll / total) * 100),
    normalPct: Math.round((normalAll / total) * 100),
    affectedAmongMalesPct: males.length ? Math.round((affectedMales / males.length) * 100) : 0,
    affectedAmongFemalesPct: females.length ? Math.round((affectedFemales / females.length) * 100) : 0,
    carrierAmongFemalesPct: females.length ? Math.round((carrierFemales / females.length) * 100) : 0,
    mosaicAmongFemalesPct: females.length ? Math.round((mosaicFemales / females.length) * 100) : 0,
  };
}
