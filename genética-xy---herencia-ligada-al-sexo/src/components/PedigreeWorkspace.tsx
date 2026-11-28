import React, { useMemo, useState } from 'react';
import {
  CheckCircle2,
  HelpCircle,
  RotateCcw,
  XCircle,
} from 'lucide-react';
import {
  PEDIGREE_CASES,
  PEDIGREE_PATTERN_OPTIONS,
  PedigreeCase,
  PedigreeIndividual,
  PedigreePattern,
} from '../data/pedigrees';

type PedigreeMode = 'pattern' | 'genotypes';

export const PedigreeWorkspace: React.FC = () => {
  const [selectedCaseId, setSelectedCaseId] = useState<string>(PEDIGREE_CASES[0].id);
  const [mode, setMode] = useState<PedigreeMode>('pattern');

  // Pattern mode state
  const [selectedPattern, setSelectedPattern] = useState<PedigreePattern | null>(null);
  const [patternChecked, setPatternChecked] = useState<boolean>(false);
  const [showClue, setShowClue] = useState<boolean>(false);

  // Genotype mode state
  const [selectedIndividualId, setSelectedIndividualId] = useState<string>('I-1');
  const [assignedGenotypes, setAssignedGenotypes] = useState<Record<string, string>>({});
  const [genotypesChecked, setGenotypesChecked] = useState<boolean>(false);

  const activeCase: PedigreeCase = useMemo(
    () => PEDIGREE_CASES.find((c) => c.id === selectedCaseId) ?? PEDIGREE_CASES[0],
    [selectedCaseId]
  );

  const selectedIndividual: PedigreeIndividual = useMemo(
    () =>
      activeCase.individuals.find((ind) => ind.id === selectedIndividualId) ??
      activeCase.individuals[0],
    [activeCase, selectedIndividualId]
  );

  const handleSelectCase = (id: string) => {
    const nextCase = PEDIGREE_CASES.find((c) => c.id === id) ?? PEDIGREE_CASES[0];
    setSelectedCaseId(id);
    setSelectedPattern(null);
    setPatternChecked(false);
    setShowClue(false);
    setAssignedGenotypes({});
    setGenotypesChecked(false);
    setSelectedIndividualId(nextCase.individuals[0].id);
  };

  const handleAssignGenotype = (indId: string, genotype: string) => {
    setAssignedGenotypes((prev) => ({
      ...prev,
      [indId]: genotype,
    }));
    if (genotypesChecked) {
      setGenotypesChecked(false);
    }
  };

  const allGenotypesAssigned = activeCase.individuals.every(
    (ind) => Boolean(assignedGenotypes[ind.id])
  );

  const correctGenotypeCount = activeCase.individuals.filter(
    (ind) => assignedGenotypes[ind.id] === ind.expectedGenotype
  ).length;

  const isPatternCorrect = selectedPattern === activeCase.correctPattern;

  const individualMap = useMemo(() => {
    const map: Record<string, PedigreeIndividual> = {};
    for (const ind of activeCase.individuals) {
      map[ind.id] = ind;
    }
    return map;
  }, [activeCase]);

  return (
    <section className="max-w-7xl mx-auto px-4 sm:px-6 lg:px-8 py-6 sm:py-8">
      {/* Encabezado */}
      <div className="mb-6 flex flex-col sm:flex-row sm:items-end justify-between gap-4">
        <div>
          <div className="flex items-center gap-2 text-xs text-slate-500">
            <span>Análisis genealógico</span>
            <span aria-hidden="true">·</span>
            <span>{activeCase.traitName}</span>
          </div>
          <h1 className="font-display text-2xl sm:text-3xl font-semibold tracking-tight text-slate-900 mt-1">
            Árboles Genealógicos (Pedigríes)
          </h1>
          <p className="text-sm sm:text-base text-slate-600 max-w-3xl mt-1">
            Deduce el patrón de herencia ligada al sexo observando la transmisión entre generaciones o asigna el genotipo exacto a cada integrante de la familia.
          </p>
        </div>

        {/* Selector de modo funcional */}
        <div className="flex items-center gap-1 p-1 bg-slate-200/70 rounded-lg shrink-0 self-start sm:self-auto">
          <button
            type="button"
            onClick={() => setMode('pattern')}
            className={`px-3 py-1.5 text-xs font-medium rounded-md transition-colors whitespace-nowrap shrink-0 ${
              mode === 'pattern'
                ? 'bg-white text-slate-900 shadow-sm'
                : 'text-slate-600 hover:text-slate-900'
            }`}
          >
            1. Identificar patrón
          </button>
          <button
            type="button"
            onClick={() => setMode('genotypes')}
            className={`px-3 py-1.5 text-xs font-medium rounded-md transition-colors whitespace-nowrap shrink-0 ${
              mode === 'genotypes'
                ? 'bg-white text-slate-900 shadow-sm'
                : 'text-slate-600 hover:text-slate-900'
            }`}
          >
            2. Asignar genotipos
          </button>
        </div>
      </div>

      {/* Selector de caso clínico */}
      <div className="mb-6 grid grid-cols-1 sm:grid-cols-2 lg:grid-cols-4 gap-3">
        {PEDIGREE_CASES.map((c) => {
          const isActive = c.id === activeCase.id;
          return (
            <button
              key={c.id}
              type="button"
              onClick={() => handleSelectCase(c.id)}
              className={`text-left px-4 py-3 rounded-xl border transition-colors ${
                isActive
                  ? 'bg-sky-50 border-sky-700 text-sky-950'
                  : 'bg-white border-slate-200 text-slate-700 hover:border-slate-300'
              }`}
            >
              <div className="text-xs font-semibold text-slate-900 truncate">
                {c.title}
              </div>
              <div className="text-[11px] text-slate-500 mt-0.5 truncate">
                {c.traitName}
              </div>
            </button>
          );
        })}
      </div>

      <div className="grid grid-cols-1 lg:grid-cols-12 gap-6 items-start">
        {/* Escenario SVG del Árbol Genealógico */}
        <div className="lg:col-span-8 bg-white border border-slate-200 rounded-xl p-5 sm:p-6">
          <div className="flex flex-wrap items-center justify-between gap-3 mb-4">
            <div>
              <h2 className="font-display text-base font-semibold text-slate-900">
                {activeCase.title}
              </h2>
              <p className="text-xs text-slate-600 mt-0.5">{activeCase.description}</p>
            </div>
          </div>

          {/* Leyenda clara de simbología estándar */}
          <div className="mb-4 flex flex-wrap items-center gap-5 text-xs text-slate-600 pb-3 border-b border-slate-100">
            <div className="flex items-center gap-1.5">
              <span className="inline-block w-3.5 h-3.5 border-2 border-slate-700 bg-white" />
              <span>Varón sano (XY)</span>
            </div>
            <div className="flex items-center gap-1.5">
              <span className="inline-block w-3.5 h-3.5 border-2 border-slate-900 bg-slate-900" />
              <span>Varón afectado (XY)</span>
            </div>
            <div className="flex items-center gap-1.5">
              <span className="inline-block w-3.5 h-3.5 rounded-full border-2 border-slate-700 bg-white" />
              <span>Mujer sana (XX)</span>
            </div>
            <div className="flex items-center gap-1.5">
              <span className="inline-block w-3.5 h-3.5 rounded-full border-2 border-slate-900 bg-slate-900" />
              <span>Mujer afectada (XX)</span>
            </div>
          </div>

          {/* Diagrama SVG interactivo */}
          <div className="overflow-x-auto">
            <svg
              viewBox="0 0 740 345"
              className="w-full min-w-[540px] h-auto select-none"
              role="img"
              aria-label={`Árbol genealógico ${activeCase.title}`}
            >
              {/* Etiquetas de generación */}
              <text x="24" y="64" className="fill-slate-400 font-display text-sm font-semibold">
                I
              </text>
              <text x="24" y="174" className="fill-slate-400 font-display text-sm font-semibold">
                II
              </text>
              <text x="24" y="284" className="fill-slate-400 font-display text-sm font-semibold">
                III
              </text>

              {/* Líneas horizontales sutiles de guía generacional */}
              <line x1="48" y1="58" x2="710" y2="58" stroke="#f1f5f9" strokeWidth="1" />
              <line x1="48" y1="168" x2="710" y2="168" stroke="#f1f5f9" strokeWidth="1" />
              <line x1="48" y1="278" x2="710" y2="278" stroke="#f1f5f9" strokeWidth="1" />

              {/* Conexiones familiares */}
              {activeCase.partnerships.map((part) => {
                const p1 = individualMap[part.partner1Id];
                const p2 = individualMap[part.partner2Id];
                if (!p1 || !p2) return null;

                const leftP = p1.x < p2.x ? p1 : p2;
                const rightP = p1.x < p2.x ? p2 : p1;
                const midX = (leftP.x + rightP.x) / 2;

                const children = part.childrenIds
                  .map((cid) => individualMap[cid])
                  .filter(Boolean);
                const minChildX = Math.min(...children.map((c) => c.x));
                const maxChildX = Math.max(...children.map((c) => c.x));
                const firstChildY = children[0]?.y ?? p1.y + 110;
                const siblingBarY = (p1.y + firstChildY) / 2 + 8;

                return (
                  <g key={part.id} stroke="#64748b" strokeWidth="2" fill="none">
                    {/* Línea de emparejamiento */}
                    <line
                      x1={leftP.x + 20}
                      y1={leftP.y}
                      x2={rightP.x - 20}
                      y2={rightP.y}
                    />
                    {/* Tallo vertical desde la pareja */}
                    <line x1={midX} y1={leftP.y} x2={midX} y2={siblingBarY} />
                    {/* Barra horizontal de hermanos */}
                    <line
                      x1={Math.min(minChildX, midX)}
                      y1={siblingBarY}
                      x2={Math.max(maxChildX, midX)}
                      y2={siblingBarY}
                    />
                    {/* Tallos hacia cada hijo */}
                    {children.map((child) => (
                      <line
                        key={`stem-${part.id}-${child.id}`}
                        x1={child.x}
                        y1={siblingBarY}
                        x2={child.x}
                        y2={child.y - 20}
                      />
                    ))}
                  </g>
                );
              })}

              {/* Nodos de individuos */}
              {activeCase.individuals.map((ind) => {
                const isSelected =
                  mode === 'genotypes' && selectedIndividualId === ind.id;
                const userGeno = assignedGenotypes[ind.id];
                const isVerifiedCorrect =
                  genotypesChecked && userGeno === ind.expectedGenotype;
                const isVerifiedWrong =
                  genotypesChecked && userGeno !== ind.expectedGenotype;

                const strokeColor = isSelected
                  ? '#0369a1'
                  : isVerifiedCorrect
                    ? '#059669'
                    : isVerifiedWrong
                      ? '#dc2626'
                      : '#0f172a';

                const fillColor = ind.affected ? '#0f172a' : '#ffffff';

                return (
                  <g
                    key={ind.id}
                    onClick={() => {
                      if (mode === 'genotypes') {
                        setSelectedIndividualId(ind.id);
                      }
                    }}
                    className={mode === 'genotypes' ? 'cursor-pointer' : ''}
                  >
                    {/* Anillo de selección */}
                    {isSelected && (
                      <circle
                        cx={ind.x}
                        cy={ind.y}
                        r="27"
                        fill="none"
                        stroke="#0284c7"
                        strokeWidth="2"
                        strokeDasharray="4 3"
                      />
                    )}

                    {ind.sex === 'M' ? (
                      <rect
                        x={ind.x - 18}
                        y={ind.y - 18}
                        width="36"
                        height="36"
                        rx="3"
                        fill={fillColor}
                        stroke={strokeColor}
                        strokeWidth={isSelected ? '3' : '2.2'}
                      />
                    ) : (
                      <circle
                        cx={ind.x}
                        cy={ind.y}
                        r="19"
                        fill={fillColor}
                        stroke={strokeColor}
                        strokeWidth={isSelected ? '3' : '2.2'}
                      />
                    )}

                    {/* Etiqueta de individuo (I-1, II-2...) */}
                    <text
                      x={ind.x}
                      y={ind.y + 33}
                      textAnchor="middle"
                      className="fill-slate-700 font-mono text-[11px] font-semibold"
                    >
                      {ind.label}
                    </text>

                    {/* Genotipo asignado en modo 2 */}
                    {mode === 'genotypes' && (
                      <text
                        x={ind.x}
                        y={ind.y + 47}
                        textAnchor="middle"
                        className={`font-mono text-[11px] font-semibold ${
                          isVerifiedCorrect
                            ? 'fill-emerald-700'
                            : isVerifiedWrong
                              ? 'fill-rose-700'
                              : userGeno
                                ? 'fill-sky-700'
                                : 'fill-slate-400'
                        }`}
                      >
                        {userGeno || '?'}
                      </text>
                    )}
                  </g>
                );
              })}
            </svg>
          </div>
        </div>

        {/* Panel derecho de resolución */}
        <aside className="lg:col-span-4 bg-white border border-slate-200 rounded-xl p-5 space-y-5">
          {mode === 'pattern' ? (
            <>
              <div>
                <h2 className="font-display text-base font-semibold text-slate-900">
                  ¿Qué patrón de herencia muestra?
                </h2>
                <p className="text-xs text-slate-600 mt-1">
                  Observa las reglas de transmisión padre-hijo, padre-hija y salto generacional.
                </p>
              </div>

              <div className="space-y-2">
                {PEDIGREE_PATTERN_OPTIONS.map((opt) => {
                  const isSel = selectedPattern === opt.id;
                  const isAns = opt.id === activeCase.correctPattern;

                  let classes =
                    'border-slate-200 bg-white hover:bg-slate-50 text-slate-800';
                  if (patternChecked) {
                    if (isAns) {
                      classes = 'border-emerald-600 bg-emerald-50/70 text-emerald-950';
                    } else if (isSel && !isAns) {
                      classes = 'border-rose-500 bg-rose-50/70 text-rose-950';
                    }
                  } else if (isSel) {
                    classes = 'border-sky-700 bg-sky-50 text-sky-950';
                  }

                  return (
                    <button
                      key={opt.id}
                      type="button"
                      onClick={() => {
                        setSelectedPattern(opt.id);
                        if (patternChecked) setPatternChecked(false);
                      }}
                      className={`w-full text-left p-3.5 rounded-lg border transition-colors ${classes}`}
                    >
                      <div className="text-xs sm:text-sm font-semibold">{opt.label}</div>
                      <div className="text-xs text-slate-600 mt-1 leading-snug">
                        {opt.shortRule}
                      </div>
                    </button>
                  );
                })}
              </div>

              {showClue && (
                <div className="rounded-lg border border-amber-200 bg-amber-50/70 p-3.5 text-xs text-amber-950">
                  <div className="font-semibold flex items-center gap-1.5 mb-1">
                    <HelpCircle className="w-3.5 h-3.5 text-amber-700" aria-hidden="true" />
                    Pista diagnóstica
                  </div>
                  {activeCase.diagnosticClue}
                </div>
              )}

              <div className="flex items-center justify-between gap-2 pt-2 border-t border-slate-100">
                <button
                  type="button"
                  onClick={() => setShowClue((s) => !s)}
                  className="px-3 py-2 text-xs font-medium rounded-lg border border-slate-200 text-slate-700 hover:bg-slate-50 transition-colors"
                >
                  {showClue ? 'Ocultar pista' : 'Ver pista'}
                </button>
                <button
                  type="button"
                  disabled={!selectedPattern}
                  onClick={() => setPatternChecked(true)}
                  className="px-4 py-2 text-xs font-medium rounded-lg bg-sky-700 hover:bg-sky-800 disabled:bg-slate-200 disabled:text-slate-400 text-white transition-colors"
                >
                  Comprobar patrón
                </button>
              </div>

              {patternChecked && (
                <div
                  className={`rounded-lg border p-4 text-xs leading-relaxed ${
                    isPatternCorrect
                      ? 'border-emerald-200 bg-emerald-50/70 text-emerald-950'
                      : 'border-rose-200 bg-rose-50/70 text-rose-950'
                  }`}
                >
                  <div className="font-semibold flex items-center gap-1.5 mb-1.5">
                    {isPatternCorrect ? (
                      <>
                        <CheckCircle2 className="w-4 h-4 text-emerald-700" aria-hidden="true" />
                        <span>Diagnóstico correcto: {activeCase.patternLabel}</span>
                      </>
                    ) : (
                      <>
                        <XCircle className="w-4 h-4 text-rose-700" aria-hidden="true" />
                        <span>Patrón correcto: {activeCase.patternLabel}</span>
                      </>
                    )}
                  </div>
                  <p className="text-slate-800">{activeCase.patternExplanation}</p>
                </div>
              )}
            </>
          ) : (
            <>
              <div>
                <div className="flex items-center justify-between gap-2">
                  <h2 className="font-display text-base font-semibold text-slate-900">
                    Asignar genotipos
                  </h2>
                  <span className="font-mono text-xs text-slate-500 tabular-nums">
                    {Object.keys(assignedGenotypes).length} / {activeCase.individuals.length}
                  </span>
                </div>
                <p className="text-xs text-slate-600 mt-1">
                  Haz clic en un símbolo del árbol y elige su genotipo exacto según el patrón ({activeCase.patternLabel.toLowerCase()}).
                </p>
              </div>

              {/* Selector rápido de individuo */}
              <div className="rounded-lg border border-slate-200 bg-slate-50/70 p-3.5">
                <div className="flex items-center justify-between text-xs mb-2">
                  <span className="text-slate-500">Individuo seleccionado</span>
                  <span className="font-mono font-semibold text-slate-900">
                    {selectedIndividual.label} ·{' '}
                    {selectedIndividual.sex === 'M' ? 'Varón (XY)' : 'Mujer (XX)'}
                  </span>
                </div>
                <div className="text-xs text-slate-700 mb-3">
                  Fenotipo:{' '}
                  <strong className="font-semibold text-slate-900">
                    {selectedIndividual.affected ? 'Afectado/a' : 'Sano/a (no manifiesta el rasgo)'}
                  </strong>
                </div>

                <div className="grid grid-cols-3 gap-1.5">
                  {activeCase.genotypeOptions.map((geno) => {
                    const isPicked = assignedGenotypes[selectedIndividual.id] === geno;
                    return (
                      <button
                        key={geno}
                        type="button"
                        onClick={() => handleAssignGenotype(selectedIndividual.id, geno)}
                        className={`py-2 px-2 rounded-md border font-mono text-xs font-semibold transition-colors ${
                          isPicked
                            ? 'bg-sky-700 border-sky-700 text-white'
                            : 'bg-white border-slate-300 text-slate-800 hover:bg-slate-50'
                        }`}
                      >
                        {geno}
                      </button>
                    );
                  })}
                </div>
              </div>

              <div className="flex items-center justify-between gap-2 pt-2 border-t border-slate-100">
                <button
                  type="button"
                  onClick={() => {
                    setAssignedGenotypes({});
                    setGenotypesChecked(false);
                  }}
                  className="px-3 py-2 text-xs font-medium rounded-lg border border-slate-200 text-slate-700 hover:bg-slate-50 transition-colors flex items-center gap-1"
                >
                  <RotateCcw className="w-3.5 h-3.5" aria-hidden="true" />
                  Limpiar
                </button>
                <button
                  type="button"
                  disabled={!allGenotypesAssigned}
                  onClick={() => setGenotypesChecked(true)}
                  className="px-4 py-2 text-xs font-medium rounded-lg bg-sky-700 hover:bg-sky-800 disabled:bg-slate-200 disabled:text-slate-400 text-white transition-colors"
                >
                  Comprobar genotipos
                </button>
              </div>

              {genotypesChecked && (
                <div
                  className={`rounded-lg border p-4 text-xs leading-relaxed ${
                    correctGenotypeCount === activeCase.individuals.length
                      ? 'border-emerald-200 bg-emerald-50/70 text-emerald-950'
                      : 'border-amber-200 bg-amber-50/70 text-amber-950'
                  }`}
                >
                  <div className="font-semibold tabular-nums mb-1">
                    Aciertos: {correctGenotypeCount} de {activeCase.individuals.length} individuos
                  </div>
                  {correctGenotypeCount === activeCase.individuals.length ? (
                    <p className="text-slate-800">
                      Has deducido correctamente todos los genotipos y portadoras obligadas del árbol genealógico.
                    </p>
                  ) : (
                    <p className="text-slate-800">
                      Los nodos marcados en rojo requieren revisión. Haz clic en cada uno en el árbol y verifica el sexo (XX vs XY) y la descendencia.
                    </p>
                  )}
                </div>
              )}
            </>
          )}
        </aside>
      </div>
    </section>
  );
};
