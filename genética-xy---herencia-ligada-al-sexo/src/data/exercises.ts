export type ExerciseLevel = 1 | 2 | 3;

export type ExerciseType = 'choice' | 'punnett';

export interface ChoiceExercise {
  id: string;
  level: ExerciseLevel;
  type: 'choice';
  topic: string;
  title: string;
  prompt: string;
  contextNote?: string;
  options: Array<{
    id: string;
    label: string;
    detail?: string;
  }>;
  correctOptionId: string;
  hint: string;
  explanation: string;
  examTrap?: string;
}

export interface PunnettExercise {
  id: string;
  level: ExerciseLevel;
  type: 'punnett';
  topic: string;
  title: string;
  prompt: string;
  motherLabel: string;
  fatherLabel: string;
  motherGametes: [string, string];
  fatherGametes: [string, string];
  // Allowed genotype strings in the dropdown/selector buttons
  candidateGenotypes: string[];
  // Expected 4 cells in row-major order: [r0c0, r0c1, r1c0, r1c1]
  // where row = motherGamete[r], col = fatherGamete[c]
  expectedCells: [string, string, string, string];
  followUpQuestion: string;
  followUpOptions: Array<{ id: string; label: string }>;
  correctFollowUpId: string;
  hint: string;
  explanation: string;
}

export type Exercise = ChoiceExercise | PunnettExercise;

export const EXERCISES: Exercise[] = [
  // NIVEL 1 · FUNDAMENTOS
  {
    id: 'n1-hemicigosis',
    level: 1,
    type: 'choice',
    topic: 'Hemicigosis en XY',
    title: '¿Por qué el daltonismo es más frecuente en varones?',
    prompt:
      'En la especie humana, el daltonismo se debe a un alelo recesivo (Xᵈ) situado en la región diferencial del cromosoma X. ¿Por qué un solo alelo Xᵈ basta para que un varón sea daltónico, mientras que una mujer con XᴰXᵈ tiene visión normal?',
    options: [
      {
        id: 'a',
        label: 'Porque el cromosoma Y carece del locus homólogo para ese gen',
        detail: 'Los varones son hemicigóticos para los genes de la región diferencial del X.',
      },
      {
        id: 'b',
        label: 'Porque el cromosoma Y inactiva al cromosoma X en los varones',
      },
      {
        id: 'c',
        label: 'Porque el alelo Xᵈ se comporta como dominante en los varones y recesivo en mujeres',
      },
      {
        id: 'd',
        label: 'Porque las mujeres heredan siempre dos copias del cromosoma X de su madre',
      },
    ],
    correctOptionId: 'a',
    hint: 'Compara el tamaño y los genes presentes en el cromosoma X frente al cromosoma Y.',
    explanation:
      'El cromosoma Y es mucho más corto y carece de copia homóloga para la mayoría de los genes del X. Por ello, los varones (XY) son hemicigóticos: no hay un segundo alelo dominante Xᴰ que enmascare al alelo recesivo Xᵈ.',
  },
  {
    id: 'n1-punnett-portadora',
    level: 1,
    type: 'punnett',
    topic: 'Cruce clásico · Daltonismo',
    title: 'Construye el cruce: madre portadora × padre sano',
    prompt:
      'Completa el cuadro de Punnett para el cruce entre una mujer portadora de daltonismo (XᴰXᵈ) y un varón con visión normal (XᴰY), y responde a la pregunta sobre la descendencia.',
    motherLabel: 'Madre portadora (XᴰXᵈ)',
    fatherLabel: 'Padre normal (XᴰY)',
    motherGametes: ['Xᴰ', 'Xᵈ'],
    fatherGametes: ['Xᴰ', 'Y'],
    candidateGenotypes: ['XᴰXᴰ', 'XᴰXᵈ', 'XᵈXᵈ', 'XᴰY', 'XᵈY'],
    expectedCells: ['XᴰXᴰ', 'XᴰY', 'XᴰXᵈ', 'XᵈY'],
    followUpQuestion: 'Según tu cuadro, ¿qué porcentaje del TOTAL de hijos serán varones daltónicos?',
    followUpOptions: [
      { id: '0', label: '0 % (0 de 4)' },
      { id: '25', label: '25 % (1 de 4)' },
      { id: '50', label: '50 % (2 de 4)' },
      { id: '75', label: '75 % (3 de 4)' },
    ],
    correctFollowUpId: '25',
    hint: 'Combina cada óvulo de la madre (filas: Xᴰ y Xᵈ) con cada espermatozoide del padre (columnas: Xᴰ e Y). Recuerda escribir siempre X antes que Y.',
    explanation:
      'Las cuatro combinaciones equiprobables son: XᴰXᴰ (mujer sana), XᴰY (varón sano), XᴰXᵈ (mujer portadora) y XᵈY (varón daltónico). Solo 1 de las 4 casillas (25 %) corresponde a un varón daltónico.',
  },
  {
    id: 'n1-transmision-padre',
    level: 1,
    type: 'choice',
    topic: 'Herencia paterna en X',
    title: '¿Puede un padre transmitir la hemofilia a su hijo varón?',
    prompt:
      'Un varón con hemofilia A (XʰY) tiene hijos con una mujer sana no portadora (XᴴXᴴ). ¿Cuál es la probabilidad de que tengan un hijo varón con hemofilia?',
    options: [
      { id: '0', label: '0 % · Ningún hijo varón heredará el alelo Xʰ' },
      { id: '25', label: '25 % · Uno de cada cuatro descendientes será varón hemofílico' },
      { id: '50', label: '50 % · La mitad de los varones serán afectados' },
      { id: '100', label: '100 % · Todos los hijos varones heredan el rasgo del padre' },
    ],
    correctOptionId: '0',
    hint: 'Piensa qué cromosoma sexual entrega exactamente un padre biológico a un hijo varón.',
    explanation:
      'Para que un descendiente sea varón (XY), el padre debe aportar obligatoriamente su cromosoma Y, nunca su cromosoma Xʰ. La madre (XᴴXᴴ) siempre aporta Xᴴ, por lo que todos los hijos varones serán XᴴY (sanos). En cambio, el 100 % de las hijas serán portadoras (XᴴXʰ).',
    examTrap: 'Nunca existe transmisión de padre a hijo varón en caracteres ligados al cromosoma X.',
  },
  {
    id: 'n1-portadora-obligada',
    level: 1,
    type: 'choice',
    topic: 'Portadoras obligadas',
    title: 'Identifica a la portadora obligada',
    prompt:
      'Sofía tiene coagulación sanguínea normal, pero su padre padece hemofilia A (recesiva ligada al X). Su madre es sana no portadora (XᴴXᴴ). ¿Cuál es el genotipo seguro de Sofía?',
    options: [
      { id: 'xhxh', label: 'XʰXʰ (homocigota recesiva)' },
      { id: 'xh_port', label: 'XᴴXʰ (portadora obligada)' },
      { id: 'xh_sana', label: 'XᴴXᴴ (no portadora)' },
      { id: 'indet', label: 'No se puede determinar sin hacer prueba genética' },
    ],
    correctOptionId: 'xh_port',
    hint: 'Sofía es mujer (XX). Uno de sus cromosomas X procede de su padre, que solo tiene un cromosoma X.',
    explanation:
      'Un padre con hemofilia (XʰY) transmite su único cromosoma Xʰ al 100 % de sus hijas. Como la madre solo aporta Xᴴ, Sofía es necesariamente heterocigota portadora (XᴴXʰ).',
  },

  // NIVEL 2 · CRUCES Y PROBABILIDADES
  {
    id: 'n2-trampa-condicional',
    level: 2,
    type: 'choice',
    topic: 'Probabilidad condicional vs. total',
    title: 'Matiz clave de examen: «si el bebé es varón»',
    prompt:
      'Una mujer portadora de hemofilia (XᴴXʰ) y un varón sano (XᴴY) esperan un bebé. La ecografía confirma que el bebé es VARÓN. Sabiendo que es varón, ¿cuál es la probabilidad de que tenga hemofilia?',
    options: [
      { id: '25', label: '25 % (1/4)' },
      { id: '50', label: '50 % (1/2)' },
      { id: '75', label: '75 % (3/4)' },
      { id: '0', label: '0 % (0/4)' },
    ],
    correctOptionId: '50',
    hint: 'Como ya sabes que el bebé es varón (recibió el Y del padre), el espacio muestral se reduce únicamente a los dos posibles óvulos maternos.',
    explanation:
      'Si ya sabemos que el bebé es varón (XY), recibió el cromosoma Y del padre. Su fenotipo depende solo de qué cromosoma X reciba de su madre portadora (Xᴴ o Xʰ): 1/2 = 50 %. Sin saber el sexo de antemano, la probabilidad de tener «un hijo varón con hemofilia» sería 1/2 (ser varón) × 1/2 (recibir Xʰ) = 1/4 = 25 %.',
    examTrap:
      'Distingue siempre: «probabilidad de tener un varón afectado» (25 %) vs. «si es varón, probabilidad de que esté afectado» (50 %).',
  },
  {
    id: 'n2-drosophila-cruzada',
    level: 2,
    type: 'punnett',
    topic: 'Experimento de Morgan · Drosophila',
    title: 'Herencia cruzada en Drosophila melanogaster',
    prompt:
      'Cruza una hembra de ojos blancos (XʷXʷ) con un macho silvestre de ojos rojos (XᴿY). Completa el cuadro de Punnett e indica el resultado fenotípico.',
    motherLabel: 'Hembra ojos blancos (XʷXʷ)',
    fatherLabel: 'Macho ojos rojos (XᴿY)',
    motherGametes: ['Xʷ', 'Xʷ'],
    fatherGametes: ['Xᴿ', 'Y'],
    candidateGenotypes: ['XᴿXᴿ', 'XᴿXʷ', 'XʷXʷ', 'XᴿY', 'XʷY'],
    expectedCells: ['XᴿXʷ', 'XʷY', 'XᴿXʷ', 'XʷY'],
    followUpQuestion: '¿Qué proporción fenotípica se obtiene en esta generación F1?',
    followUpOptions: [
      { id: 'criss', label: '100 % hembras ojos rojos y 100 % machos ojos blancos' },
      { id: 'allred', label: '100 % de ambos sexos con ojos rojos' },
      { id: 'fifty', label: '50 % machos ojos rojos y 50 % hembras ojos blancos' },
      { id: 'quarter', label: '75 % ojos rojos y 25 % ojos blancos sin distinción de sexo' },
    ],
    correctFollowUpId: 'criss',
    hint: 'Todas las hembras heredan el Xᴿ del padre (dominante) y un Xʷ de la madre; todos los machos heredan Y del padre y Xʷ de la madre.',
    explanation:
      'Este patrón se conoce como herencia cruzada (criss-cross): las hijas muestran el fenotipo del padre (ojos rojos, XᴿXʷ) y los hijos varones muestran el fenotipo de la madre (ojos blancos, XʷY).',
  },
  {
    id: 'n2-deduccion-padres',
    level: 2,
    type: 'choice',
    topic: 'Deducción de genotipos parentales',
    title: 'Deduce los genotipos a partir de los hijos',
    prompt:
      'Una pareja con visión normal tiene dos hijos: una hija con visión normal y un hijo varón daltónico. Si tienen un tercer hijo, ¿cuál es la probabilidad de que sea una NIÑA daltónica?',
    options: [
      { id: '0', label: '0 %' },
      { id: '25', label: '25 %' },
      { id: '50', label: '50 %' },
      { id: '12.5', label: '12,5 %' },
    ],
    correctOptionId: '0',
    hint: 'Deduce primero el genotipo del padre. El padre tiene visión normal y es XY.',
    explanation:
      'El padre tiene visión normal, por lo que su genotipo es obligatoriamente XᴰY. La madre es portadora (XᴰXᵈ) porque tuvo un hijo varón daltónico (XᵈY). Como el padre siempre aporta Xᴰ a sus hijas, ninguna hija podrá ser XᵈXᵈ (0 % de niñas daltónicas; aunque la mitad de las niñas serán portadoras XᴰXᵈ).',
  },
  {
    id: 'n2-mujer-afectada',
    level: 2,
    type: 'choice',
    topic: 'Requisitos para mujer afectada',
    title: '¿Cómo puede nacer una mujer daltónica?',
    prompt:
      'Para que una pareja tenga probabilidad distinta de cero de engendrar una hija mujer con daltonismo (XᵈXᵈ), ¿qué condición deben cumplir los progenitores?',
    options: [
      { id: 'both', label: 'El padre debe ser daltónico (XᵈY) y la madre portadora (XᴰXᵈ) o daltónica (XᵈXᵈ)' },
      { id: 'motheronly', label: 'Basta con que la madre sea portadora (XᴰXᵈ), aunque el padre sea sano' },
      { id: 'fatheronly', label: 'Basta con que el padre sea daltónico (XᵈY), aunque la madre sea XᴰXᴰ' },
      { id: 'impossible', label: 'Es biológicamente imposible que una mujer sea daltónica' },
    ],
    correctOptionId: 'both',
    hint: 'Para ser XᵈXᵈ, la hija necesita recibir un alelo Xᵈ de su madre y otro alelo Xᵈ de su padre.',
    explanation:
      'La hija necesita recibir Xᵈ tanto en el óvulo como en el espermatozoide. Como el padre solo posee un cromosoma X, si aporta Xᵈ significa que es obligatoriamente daltónico (XᵈY). Y la madre debe poseer al menos un alelo Xᵈ (portadora o daltónica).',
  },

  // NIVEL 3 · CASOS AVANZADOS Y EXCEPCIONES
  {
    id: 'n3-dominante-x',
    level: 3,
    type: 'punnett',
    topic: 'Herencia dominante ligada al X',
    title: 'Raquitismo hipofosfatémico (Dominante ligado al X)',
    prompt:
      'Un varón afectado con raquitismo hipofosfatémico (XᴿY) tiene descendencia con una mujer sana (XʳXʳ). Completa el cuadro de Punnett y analiza la proporción esperada.',
    motherLabel: 'Madre sana (XʳXʳ)',
    fatherLabel: 'Padre afectado (XᴿY)',
    motherGametes: ['Xʳ', 'Xʳ'],
    fatherGametes: ['Xᴿ', 'Y'],
    candidateGenotypes: ['XᴿXᴿ', 'XᴿXʳ', 'XʳXʳ', 'XᴿY', 'XʳY'],
    expectedCells: ['XᴿXʳ', 'XʳY', 'XᴿXʳ', 'XʳY'],
    followUpQuestion: '¿Qué conclusión diagnóstica se cumple en este cruce dominante ligado al X?',
    followUpOptions: [
      { id: 'daughters', label: 'El 100 % de las hijas estarán afectadas y el 0 % de los varones' },
      { id: 'sons', label: 'El 100 % de los varones estarán afectados y el 0 % de las hijas' },
      { id: 'carriers', label: 'Todas las hijas serán portadoras sanas sin síntomas' },
      { id: 'half', label: '50 % de los varones y 50 % de las hijas estarán afectados' },
    ],
    correctFollowUpId: 'daughters',
    hint: 'Recuerda que Xᴿ es DOMINANTE: basta una sola copia (XᴿXʳ) para manifestar el raquitismo.',
    explanation:
      'En un rasgo dominante ligado al X, un padre afectado (XᴿY) transmite Xᴿ a todas sus hijas, que manifiestan el trastorno (XᴿXʳ), mientras que todos sus hijos varones reciben el Y sano (XʳY) y quedan libres del trastorno.',
  },
  {
    id: 'n3-carey',
    level: 3,
    type: 'choice',
    topic: 'Codominancia e inactivación del X',
    title: 'El misterio genético de los gatos carey',
    prompt:
      'Se cruza una gata carey (XᴺXᴼ, parches negros y naranjas) con un gato macho negro (XᴺY). ¿Qué fenotipos pueden aparecer en los gatitos machos y hembras?',
    options: [
      {
        id: 'a',
        label: 'Hembras: 50 % negras, 50 % carey · Machos: 50 % negros, 50 % naranjas',
      },
      {
        id: 'b',
        label: 'Hembras: 100 % carey · Machos: 100 % negros',
      },
      {
        id: 'c',
        label: 'Hembras: 50 % negras, 50 % naranjas · Machos: 50 % negros, 50 % carey',
      },
      {
        id: 'd',
        label: 'Hembras: 100 % negras · Machos: 50 % negros, 50 % naranjas',
      },
    ],
    correctOptionId: 'a',
    hint: 'Los machos XY solo heredan un cromosoma X de la madre (Xᴺ o Xᴼ). Las hembras heredan siempre Xᴺ del padre y Xᴺ o Xᴼ de la madre.',
    explanation:
      'Hembras: reciben Xᴺ del padre y con igual probabilidad Xᴺ o Xᴼ de la madre → 50 % XᴺXᴺ (negras) y 50 % XᴺXᴼ (carey). Machos: reciben Y del padre y Xᴺ o Xᴼ de la madre → 50 % XᴺY (negros) y 50 % XᴼY (naranjas). Ningún macho XY normal puede ser carey.',
  },
  {
    id: 'n3-carey-macho-xxy',
    level: 3,
    type: 'choice',
    topic: 'Aneuploidías sexuales',
    title: '¿Cuándo podría existir un gato macho carey?',
    prompt:
      'Excepcionalmente, aparece en una clínica veterinaria un gato macho con pelaje carey (manchas negras y naranjas simultáneas). ¿Cuál es la explicación cromosómica más probable?',
    options: [
      { id: 'xxy', label: 'Presenta trisomía sexual XXY (síndrome de Klinefelter felino), con genotipo XᴺXᴼY' },
      { id: 'xyy', label: 'Presenta trisomía XYY con dos cromosomas Y portadores de color' },
      { id: 'yorange', label: 'El gen del pigmento naranja mutó y pasó al cromosoma Y' },
      { id: 'xo', label: 'Tiene monosomía X0 con un único cromosoma X activo' },
    ],
    correctOptionId: 'xxy',
    hint: 'Para expresar tanto Xᴺ como Xᴼ por inactivación en mosaico, el individuo necesita tener al menos dos cromosomas X.',
    explanation:
      'Para presentar mosaico negro/naranja se requieren dos cromosomas X distintos (Xᴺ y Xᴼ). Un macho con no disyunción XXY (XᴺXᴼY) desarrolla sexo masculino por la presencia del Y, pero inactiva aleatoriamente un X en cada célula produciendo pelaje carey (y suele ser estéril).',
  },
  {
    id: 'n3-holandrico',
    level: 3,
    type: 'choice',
    topic: 'Herencia holándrica (ligada al Y)',
    title: 'Identifica un rasgo holándrico',
    prompt:
      'Un rasgo poco frecuente afecta a un abuelo, a sus dos hijos varones y a todos los nietos varones descendientes de estos, pero jamás aparece en sus hijas ni en los hijos varones de sus hijas. ¿Qué herencia explica este patrón?',
    options: [
      { id: 'y', label: 'Herencia holándrica (ligada a la región diferencial del cromosoma Y)' },
      { id: 'xrec', label: 'Herencia recesiva ligada al cromosoma X' },
      { id: 'xdom', label: 'Herencia dominante ligada al cromosoma X' },
      { id: 'mito', label: 'Herencia mitocondrial materna' },
    ],
    correctOptionId: 'y',
    hint: 'Fíjate en que el rasgo pasa exclusivamente por línea paterna (abuelo → hijos varones → nietos varones) y se detiene en las mujeres.',
    explanation:
      'La transmisión directa del 100 % de padre a hijos varones sin afectar nunca a mujeres (ni transmitirse a través de ellas) es la firma inequívoca de un gen situado en la región diferencial del cromosoma Y (herencia holándrica).',
  },
];
