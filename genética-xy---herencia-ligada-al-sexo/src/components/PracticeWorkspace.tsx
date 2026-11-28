import React, { useEffect, useMemo, useState } from 'react';
import {
  AlertCircle,
  ArrowRight,
  CheckCircle2,
  HelpCircle,
  RotateCcw,
  Shuffle,
  XCircle,
} from 'lucide-react';
import {
  EXERCISES,
  Exercise,
  ExerciseLevel,
  PunnettExercise,
} from '../data/exercises';

interface PracticeWorkspaceProps {
  solvedIds: string[];
  onMarkSolved: (id: string) => void;
  onResetProgress: () => void;
  quickChallengeSeed: number;
}

const LEVEL_TABS: Array<{ id: 'all' | ExerciseLevel; label: string }> = [
  { id: 'all', label: 'Todos los niveles' },
  { id: 1, label: 'Nivel 1 · Fundamentos' },
  { id: 2, label: 'Nivel 2 · Probabilidades' },
  { id: 3, label: 'Nivel 3 · Casos avanzados' },
];

const LEVEL_NAMES: Record<ExerciseLevel, string> = {
  1: 'Nivel 1 · Fundamentos',
  2: 'Nivel 2 · Probabilidades',
  3: 'Nivel 3 · Casos avanzados',
};

export const PracticeWorkspace: React.FC<PracticeWorkspaceProps> = ({
  solvedIds,
  onMarkSolved,
  onResetProgress,
  quickChallengeSeed,
}) => {
  const [levelFilter, setLevelFilter] = useState<'all' | ExerciseLevel>('all');
  const [currentExerciseId, setCurrentExerciseId] = useState<string>(EXERCISES[0].id);

  // State for Choice exercises
  const [selectedChoice, setSelectedChoice] = useState<string | null>(null);

  // State for Punnett exercises
  const [punnettCells, setPunnettCells] = useState<[string, string, string, string]>([
    '',
    '',
    '',
    '',
  ]);
  const [punnettFollowUp, setPunnettFollowUp] = useState<string | null>(null);

  // Feedback & hints
  const [showHint, setShowHint] = useState<boolean>(false);
  const [submissionResult, setSubmissionResult] = useState<{
    checked: boolean;
    isCorrect: boolean;
  }>({ checked: false, isCorrect: false });

  const filteredExercises = useMemo(() => {
    if (levelFilter === 'all') return EXERCISES;
    return EXERCISES.filter((e) => e.level === levelFilter);
  }, [levelFilter]);

  const currentExercise: Exercise = useMemo(() => {
    return (
      filteredExercises.find((e) => e.id === currentExerciseId) ??
      filteredExercises[0] ??
      EXERCISES[0]
    );
  }, [filteredExercises, currentExerciseId]);

  const clearAttemptState = () => {
    setSelectedChoice(null);
    setPunnettCells(['', '', '', '']);
    setPunnettFollowUp(null);
    setShowHint(false);
    setSubmissionResult({ checked: false, isCorrect: false });
  };

  // Triggered when user clicks "Reto rápido" in top bar
  useEffect(() => {
    if (quickChallengeSeed === 0) return;
    setLevelFilter('all');
    const unsolved = EXERCISES.filter((e) => !solvedIds.includes(e.id));
    const pool = unsolved.length > 0 ? unsolved : EXERCISES;
    const candidates = pool.filter((e) => e.id !== currentExerciseId);
    const chosenPool = candidates.length > 0 ? candidates : pool;
    const picked = chosenPool[Math.floor(Math.random() * chosenPool.length)];
    if (picked) {
      setCurrentExerciseId(picked.id);
      clearAttemptState();
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [quickChallengeSeed]);

  const selectExercise = (id: string) => {
    setCurrentExerciseId(id);
    clearAttemptState();
  };

  const handleLevelChange = (lvl: 'all' | ExerciseLevel) => {
    setLevelFilter(lvl);
    const nextPool = lvl === 'all' ? EXERCISES : EXERCISES.filter((e) => e.level === lvl);
    if (nextPool.length > 0 && !nextPool.some((e) => e.id === currentExerciseId)) {
      setCurrentExerciseId(nextPool[0].id);
      clearAttemptState();
    }
  };

  const handlePunnettCellChange = (idx: number, val: string) => {
    setPunnettCells((prev) => {
      const next: [string, string, string, string] = [...prev] as [string, string, string, string];
      next[idx] = val;
      return next;
    });
    if (submissionResult.checked) {
      setSubmissionResult({ checked: false, isCorrect: false });
    }
  };

  const canCheck = useMemo(() => {
    if (currentExercise.type === 'choice') {
      return selectedChoice !== null;
    }
    return punnettCells.every((c) => c !== '') && punnettFollowUp !== null;
  }, [currentExercise, selectedChoice, punnettCells, punnettFollowUp]);

  const handleCheckAnswer = () => {
    let isCorrect = false;
    if (currentExercise.type === 'choice') {
      isCorrect = selectedChoice === currentExercise.correctOptionId;
    } else {
      const cellsMatch = currentExercise.expectedCells.every(
        (exp, idx) => punnettCells[idx] === exp
      );
      const followUpMatch = punnettFollowUp === currentExercise.correctFollowUpId;
      isCorrect = cellsMatch && followUpMatch;
    }

    setSubmissionResult({ checked: true, isCorrect });
    if (isCorrect) {
      onMarkSolved(currentExercise.id);
    }
  };

  const handleNextExercise = () => {
    const idx = filteredExercises.findIndex((e) => e.id === currentExercise.id);
    const next = filteredExercises[(idx + 1) % filteredExercises.length];
    if (next) {
      selectExercise(next.id);
    }
  };

  const handleRandomExercise = () => {
    const others = filteredExercises.filter((e) => e.id !== currentExercise.id);
    const pool = others.length > 0 ? others : filteredExercises;
    const picked = pool[Math.floor(Math.random() * pool.length)];
    if (picked) selectExercise(picked.id);
  };

  const currentIdxInList = filteredExercises.findIndex((e) => e.id === currentExercise.id);
  const solvedCount = solvedIds.length;
  const totalCount = EXERCISES.length;

  return (
    <section className="max-w-7xl mx-auto px-4 sm:px-6 lg:px-8 py-6 sm:py-8">
      {/* Encabezado */}
      <div className="mb-6 flex flex-col sm:flex-row sm:items-end justify-between gap-4">
        <div>
          <div className="flex items-center gap-2 text-xs text-slate-500">
            <span>Entrenamiento progresivo</span>
            <span aria-hidden="true">·</span>
            <span className="tabular-nums font-medium text-slate-700">
              {solvedCount} de {totalCount} ejercicios superados
            </span>
          </div>
          <h1 className="font-display text-2xl sm:text-3xl font-semibold tracking-tight text-slate-900 mt-1">
            Práctica Guiada y Resolución de Problemas
          </h1>
        </div>

        <div className="flex items-center gap-2 shrink-0">
          <button
            type="button"
            onClick={handleRandomExercise}
            className="px-3.5 py-2 text-xs font-medium rounded-lg border border-slate-300 bg-white hover:bg-slate-50 text-slate-800 transition-colors flex items-center gap-1.5 whitespace-nowrap shrink-0"
          >
            <Shuffle className="w-3.5 h-3.5" aria-hidden="true" />
            Ejercicio aleatorio
          </button>
          {solvedCount > 0 && (
            <button
              type="button"
              onClick={onResetProgress}
              className="px-3 py-2 text-xs font-medium rounded-lg border border-slate-200 text-slate-600 hover:text-slate-900 hover:bg-white transition-colors flex items-center gap-1.5 whitespace-nowrap shrink-0"
            >
              <RotateCcw className="w-3.5 h-3.5" aria-hidden="true" />
              Reiniciar progreso
            </button>
          )}
        </div>
      </div>

      {/* Filtros por nivel (control segmentado funcional) */}
      <div className="mb-6 flex flex-wrap items-center gap-1 p-1 bg-slate-200/70 rounded-lg w-fit">
        {LEVEL_TABS.map((tab) => {
          const active = levelFilter === tab.id;
          return (
            <button
              key={String(tab.id)}
              type="button"
              onClick={() => handleLevelChange(tab.id)}
              className={`px-3 py-1.5 text-xs font-medium rounded-md transition-colors whitespace-nowrap shrink-0 ${
                active
                  ? 'bg-white text-slate-900 shadow-sm'
                  : 'text-slate-600 hover:text-slate-900'
              }`}
            >
              {tab.label}
            </button>
          );
        })}
      </div>

      <div className="grid grid-cols-1 lg:grid-cols-12 gap-6 items-start">
        {/* Lista lateral de ejercicios */}
        <aside className="lg:col-span-4 bg-white border border-slate-200 rounded-xl p-3 space-y-1">
          <div className="px-2.5 py-1.5 text-xs font-semibold text-slate-500">
            Lista de problemas ({filteredExercises.length})
          </div>
          {filteredExercises.map((ex, i) => {
            const isActive = ex.id === currentExercise.id;
            const isSolved = solvedIds.includes(ex.id);
            return (
              <button
                key={ex.id}
                type="button"
                onClick={() => selectExercise(ex.id)}
                className={`w-full text-left px-3 py-2.5 rounded-lg border transition-colors flex items-start gap-2.5 ${
                  isActive
                    ? 'bg-sky-50 border-sky-200 text-sky-950'
                    : 'bg-transparent border-transparent hover:bg-slate-50 text-slate-700'
                }`}
              >
                <span className="mt-0.5 shrink-0">
                  {isSolved ? (
                    <CheckCircle2
                      className="w-4 h-4 text-emerald-600"
                      aria-label="Completado"
                    />
                  ) : (
                    <span className="inline-flex items-center justify-center w-4 h-4 rounded-full border border-slate-300 text-[10px] font-mono tabular-nums text-slate-500">
                      {i + 1}
                    </span>
                  )}
                </span>
                <span className="min-w-0">
                  <span className="block text-[11px] text-slate-500">
                    N{ex.level} · {ex.topic}
                  </span>
                  <span className="block text-xs font-medium text-slate-900 leading-snug mt-0.5">
                    {ex.title}
                  </span>
                </span>
              </button>
            );
          })}
        </aside>

        {/* Área principal del ejercicio activo */}
        <div className="lg:col-span-8 bg-white border border-slate-200 rounded-xl p-5 sm:p-7">
          {/* Metadatos sin píldoras */}
          <div className="flex flex-wrap items-center justify-between gap-2 text-xs text-slate-500 pb-4 border-b border-slate-100">
            <div className="flex flex-wrap items-center gap-2">
              <span className="font-medium text-sky-800">
                {LEVEL_NAMES[currentExercise.level]}
              </span>
              <span aria-hidden="true">·</span>
              <span>{currentExercise.topic}</span>
              <span aria-hidden="true">·</span>
              <span>
                {currentExercise.type === 'punnett'
                  ? 'Construcción de Punnett'
                  : 'Análisis conceptual'}
              </span>
            </div>
            <span className="font-mono tabular-nums">
              {currentIdxInList + 1} / {filteredExercises.length}
            </span>
          </div>

          <h2 className="font-display text-xl font-semibold text-slate-900 mt-4">
            {currentExercise.title}
          </h2>
          <p className="text-sm sm:text-[15px] text-slate-700 leading-relaxed mt-2">
            {currentExercise.prompt}
          </p>

          {/* Contenido según tipo de ejercicio */}
          {currentExercise.type === 'choice' ? (
            <div className="mt-5 space-y-2.5">
              {currentExercise.options.map((opt) => {
                const isSelected = selectedChoice === opt.id;
                const isAnswer = opt.id === currentExercise.correctOptionId;

                let stateClasses =
                  'border-slate-200 bg-white hover:border-slate-300 hover:bg-slate-50/70 text-slate-800';
                if (submissionResult.checked) {
                  if (isAnswer) {
                    stateClasses = 'border-emerald-600 bg-emerald-50/70 text-emerald-950';
                  } else if (isSelected && !isAnswer) {
                    stateClasses = 'border-rose-500 bg-rose-50/70 text-rose-950';
                  }
                } else if (isSelected) {
                  stateClasses = 'border-sky-700 bg-sky-50/70 text-sky-950';
                }

                return (
                  <button
                    key={opt.id}
                    type="button"
                    onClick={() => {
                      setSelectedChoice(opt.id);
                      if (submissionResult.checked) {
                        setSubmissionResult({ checked: false, isCorrect: false });
                      }
                    }}
                    className={`w-full text-left px-4 py-3.5 rounded-lg border transition-colors flex items-start gap-3 ${stateClasses}`}
                  >
                    <span
                      className={`mt-0.5 w-4 h-4 rounded-full border shrink-0 flex items-center justify-center text-[10px] font-mono ${
                        isSelected
                          ? 'border-sky-700 bg-sky-700 text-white'
                          : 'border-slate-400 text-transparent'
                      }`}
                    >
                      •
                    </span>
                    <span className="text-sm font-medium leading-snug">{opt.label}</span>
                  </button>
                );
              })}
            </div>
          ) : (
            <PunnettExerciseInteractive
              exercise={currentExercise}
              cells={punnettCells}
              onCellChange={handlePunnettCellChange}
              followUpValue={punnettFollowUp}
              onFollowUpChange={(val) => {
                setPunnettFollowUp(val);
                if (submissionResult.checked) {
                  setSubmissionResult({ checked: false, isCorrect: false });
                }
              }}
              checked={submissionResult.checked}
            />
          )}

          {/* Pista progresiva */}
          {showHint && (
            <div className="mt-5 rounded-lg border border-amber-200 bg-amber-50/70 p-4 text-xs sm:text-sm text-amber-950">
              <div className="font-semibold flex items-center gap-1.5 mb-1">
                <HelpCircle className="w-4 h-4 text-amber-700" aria-hidden="true" />
                Pista de razonamiento
              </div>
              <p className="leading-relaxed">{currentExercise.hint}</p>
            </div>
          )}

          {/* Barra de acciones */}
          <div className="mt-6 pt-5 border-t border-slate-100 flex flex-wrap items-center justify-between gap-3">
            <button
              type="button"
              onClick={() => setShowHint((h) => !h)}
              className="px-3.5 py-2 text-xs font-medium rounded-lg border border-slate-200 text-slate-700 hover:bg-slate-50 transition-colors flex items-center gap-1.5"
            >
              <HelpCircle className="w-3.5 h-3.5" aria-hidden="true" />
              {showHint ? 'Ocultar pista' : 'Mostrar pista'}
            </button>

            <div className="flex items-center gap-2.5">
              <button
                type="button"
                disabled={!canCheck}
                onClick={handleCheckAnswer}
                className="px-4 py-2 text-xs sm:text-sm font-medium rounded-lg bg-sky-700 hover:bg-sky-800 disabled:bg-slate-200 disabled:text-slate-400 text-white transition-colors"
              >
                Comprobar respuesta
              </button>

              {submissionResult.checked && (
                <button
                  type="button"
                  onClick={handleNextExercise}
                  className="px-4 py-2 text-xs sm:text-sm font-medium rounded-lg border border-slate-300 bg-white hover:bg-slate-50 text-slate-900 transition-colors flex items-center gap-1.5"
                >
                  Siguiente
                  <ArrowRight className="w-3.5 h-3.5" aria-hidden="true" />
                </button>
              )}
            </div>
          </div>

          {/* Retroalimentación explicativa */}
          {submissionResult.checked && (
            <div
              className={`mt-5 rounded-xl border p-4 sm:p-5 ${
                submissionResult.isCorrect
                  ? 'border-emerald-200 bg-emerald-50/70'
                  : 'border-rose-200 bg-rose-50/70'
              }`}
            >
              <div className="flex items-center gap-2">
                {submissionResult.isCorrect ? (
                  <>
                    <CheckCircle2 className="w-5 h-5 text-emerald-700 shrink-0" aria-hidden="true" />
                    <span className="font-display font-semibold text-sm text-emerald-950">
                      Respuesta correcta
                    </span>
                  </>
                ) : (
                  <>
                    <XCircle className="w-5 h-5 text-rose-700 shrink-0" aria-hidden="true" />
                    <span className="font-display font-semibold text-sm text-rose-950">
                      Revisa tu deducción
                    </span>
                  </>
                )}
              </div>
              <p className="mt-2 text-xs sm:text-sm text-slate-800 leading-relaxed">
                {currentExercise.explanation}
              </p>
              {currentExercise.type === 'choice' && currentExercise.examTrap && (
                <div className="mt-3 pt-3 border-t border-slate-200/70 flex items-start gap-2 text-xs text-slate-700">
                  <AlertCircle className="w-4 h-4 text-amber-700 shrink-0 mt-0.5" aria-hidden="true" />
                  <span>
                    <strong className="font-semibold text-slate-900">Atención en exámenes: </strong>
                    {currentExercise.examTrap}
                  </span>
                </div>
              )}
            </div>
          )}
        </div>
      </div>
    </section>
  );
};

interface PunnettExerciseInteractiveProps {
  exercise: PunnettExercise;
  cells: [string, string, string, string];
  onCellChange: (idx: number, val: string) => void;
  followUpValue: string | null;
  onFollowUpChange: (val: string) => void;
  checked: boolean;
}

const PunnettExerciseInteractive: React.FC<PunnettExerciseInteractiveProps> = ({
  exercise,
  cells,
  onCellChange,
  followUpValue,
  onFollowUpChange,
  checked,
}) => {
  return (
    <div className="mt-5 space-y-5">
      <div className="rounded-lg border border-slate-200 bg-slate-50/60 p-4">
        <div className="flex flex-wrap items-center justify-between gap-2 text-xs text-slate-600 mb-3">
          <span>
            <strong className="text-slate-900">♀</strong> {exercise.motherLabel}
          </span>
          <span>×</span>
          <span>
            <strong className="text-slate-900">♂</strong> {exercise.fatherLabel}
          </span>
        </div>

        <div className="overflow-x-auto">
          <div className="min-w-[320px] max-w-md mx-auto grid grid-cols-[72px_1fr_1fr] gap-2 items-stretch">
            <div className="rounded-md bg-white border border-slate-200 flex items-center justify-center text-xs font-medium text-slate-500">
              ♀ \ ♂
            </div>
            {exercise.fatherGametes.map((fg, cIdx) => (
              <div
                key={`fg-${cIdx}`}
                className="rounded-md bg-white border border-slate-200 py-2 text-center font-mono text-sm font-semibold text-slate-900"
              >
                {fg}
              </div>
            ))}

            {exercise.motherGametes.map((mg, rIdx) => (
              <React.Fragment key={`row-${rIdx}`}>
                <div className="rounded-md bg-white border border-slate-200 py-3 flex items-center justify-center font-mono text-sm font-semibold text-slate-900">
                  {mg}
                </div>
                {exercise.fatherGametes.map((_, cIdx) => {
                  const idx = rIdx * 2 + cIdx;
                  const val = cells[idx];
                  const isExpected = val === exercise.expectedCells[idx];

                  let borderClass = 'border-slate-300 bg-white';
                  if (checked) {
                    borderClass = isExpected
                      ? 'border-emerald-600 bg-emerald-50 text-emerald-950'
                      : 'border-rose-500 bg-rose-50 text-rose-950';
                  }

                  return (
                    <div key={`cell-${idx}`} className="flex flex-col">
                      <select
                        aria-label={`Casilla fila ${rIdx + 1} columna ${cIdx + 1}`}
                        value={val}
                        onChange={(e) => onCellChange(idx, e.target.value)}
                        className={`w-full h-11 rounded-md border px-2 font-mono text-sm font-semibold text-center focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-sky-600 ${borderClass}`}
                      >
                        <option value="">Elegir...</option>
                        {exercise.candidateGenotypes.map((g) => (
                          <option key={g} value={g}>
                            {g}
                          </option>
                        ))}
                      </select>
                      {checked && !isExpected && (
                        <span className="text-[11px] font-mono text-rose-700 text-center mt-0.5">
                          Esperado: {exercise.expectedCells[idx]}
                        </span>
                      )}
                    </div>
                  );
                })}
              </React.Fragment>
            ))}
          </div>
        </div>
      </div>

      {/* Pregunta de interpretación sobre el cuadro construido */}
      <div>
        <div className="text-sm font-medium text-slate-900 mb-2">
          {exercise.followUpQuestion}
        </div>
        <div className="grid grid-cols-1 sm:grid-cols-2 gap-2">
          {exercise.followUpOptions.map((opt) => {
            const isSelected = followUpValue === opt.id;
            const isCorrectOpt = opt.id === exercise.correctFollowUpId;

            let classes =
              'border-slate-200 bg-white hover:bg-slate-50 text-slate-800';
            if (checked) {
              if (isCorrectOpt) {
                classes = 'border-emerald-600 bg-emerald-50 text-emerald-950 font-medium';
              } else if (isSelected && !isCorrectOpt) {
                classes = 'border-rose-500 bg-rose-50 text-rose-950';
              }
            } else if (isSelected) {
              classes = 'border-sky-700 bg-sky-50 text-sky-950 font-medium';
            }

            return (
              <button
                key={opt.id}
                type="button"
                onClick={() => onFollowUpChange(opt.id)}
                className={`text-left px-3.5 py-2.5 rounded-lg border text-xs sm:text-sm transition-colors ${classes}`}
              >
                {opt.label}
              </button>
            );
          })}
        </div>
      </div>
    </div>
  );
};
