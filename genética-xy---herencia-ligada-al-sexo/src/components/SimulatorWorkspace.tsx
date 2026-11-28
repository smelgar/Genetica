import React, { useMemo, useState } from 'react';
import {
  AlertTriangle,
  CheckCircle2,
  CircleDot,
  Dna,
  RotateCcw,
  Sparkles,
  Users,
} from 'lucide-react';
import {
  TRAITS,
  TraitDefinition,
  OffspringOutcome,
  evaluateOutcome,
  computeCrossSummary,
} from '../data/genetics';
import { ChromosomePair } from './ChromosomePair';

interface SampleTallies {
  total: number;
  byKey: Record<string, { label: string; genotype: string; sexShort: string; status: OffspringOutcome['status']; count: number }>;
}

const STATUS_META: Record<
  OffspringOutcome['status'],
  { label: string; textClass: string; bgClass: string; borderClass: string }
> = {
  normal: {
    label: 'Sano / Estándar',
    textClass: 'text-sky-800',
    bgClass: 'bg-sky-50/70',
    borderClass: 'border-sky-200',
  },
  carrier: {
    label: 'Portadora',
    textClass: 'text-amber-800',
    bgClass: 'bg-amber-50/70',
    borderClass: 'border-amber-200',
  },
  affected: {
    label: 'Afectado / Variante',
    textClass: 'text-rose-800',
    bgClass: 'bg-rose-50/70',
    borderClass: 'border-rose-200',
  },
  mosaic: {
    label: 'Mosaico (Carey)',
    textClass: 'text-orange-800',
    bgClass: 'bg-orange-50/70',
    borderClass: 'border-orange-200',
  },
};

function StatusGlyph({ status }: { status: OffspringOutcome['status'] }) {
  if (status === 'normal') {
    return <CheckCircle2 className="w-3.5 h-3.5 text-sky-700 shrink-0" aria-hidden="true" />;
  }
  if (status === 'carrier') {
    return <CircleDot className="w-3.5 h-3.5 text-amber-600 shrink-0" aria-hidden="true" />;
  }
  if (status === 'mosaic') {
    return <Sparkles className="w-3.5 h-3.5 text-orange-600 shrink-0" aria-hidden="true" />;
  }
  return <AlertTriangle className="w-3.5 h-3.5 text-rose-600 shrink-0" aria-hidden="true" />;
}

export const SimulatorWorkspace: React.FC = () => {
  const [selectedTraitId, setSelectedTraitId] = useState<string>(TRAITS[0].id);
  const [motherIndex, setMotherIndex] = useState<number>(1); // Portadora por defecto
  const [fatherIndex, setFatherIndex] = useState<number>(0); // Sano por defecto
  const [selectedCellIdx, setSelectedCellIdx] = useState<number>(0);
  const [sampleTallies, setSampleTallies] = useState<SampleTallies>({
    total: 0,
    byKey: {},
  });

  const trait: TraitDefinition = useMemo(
    () => TRAITS.find((t) => t.id === selectedTraitId) ?? TRAITS[0],
    [selectedTraitId]
  );

  const safeMotherIdx = Math.min(motherIndex, trait.motherOptions.length - 1);
  const safeFatherIdx = Math.min(fatherIndex, trait.fatherOptions.length - 1);
  const mother = trait.motherOptions[safeMotherIdx];
  const father = trait.fatherOptions[safeFatherIdx];

  const punnettOutcomes: OffspringOutcome[] = useMemo(() => {
    const cells: OffspringOutcome[] = [];
    let idx = 0;
    for (let r = 0; r < 2; r++) {
      for (let c = 0; c < 2; c++) {
        cells.push(evaluateOutcome(trait, mother.gametes[r], father.gametes[c], idx));
        idx++;
      }
    }
    return cells;
  }, [trait, mother, father]);

  const summary = useMemo(() => computeCrossSummary(punnettOutcomes), [punnettOutcomes]);
  const inspectedOutcome = punnettOutcomes[selectedCellIdx] ?? punnettOutcomes[0];

  const handleSelectTrait = (newTraitId: string) => {
    const nextTrait = TRAITS.find((t) => t.id === newTraitId) ?? TRAITS[0];
    setSelectedTraitId(newTraitId);
    setMotherIndex(nextTrait.motherOptions.length > 1 ? 1 : 0);
    setFatherIndex(0);
    setSelectedCellIdx(0);
    setSampleTallies({ total: 0, byKey: {} });
  };

  const handleMotherChange = (idx: number) => {
    setMotherIndex(idx);
    setSampleTallies({ total: 0, byKey: {} });
  };

  const handleFatherChange = (idx: number) => {
    setFatherIndex(idx);
    setSampleTallies({ total: 0, byKey: {} });
  };

  const simulateOffspring = (count: number) => {
    setSampleTallies((prev) => {
      const nextByKey = { ...prev.byKey };
      for (let i = 0; i < count; i++) {
        const pick = punnettOutcomes[Math.floor(Math.random() * 4)];
        const key = `${pick.genotype}-${pick.phenotype}`;
        if (!nextByKey[key]) {
          nextByKey[key] = {
            label: pick.phenotype,
            genotype: pick.genotype,
            sexShort: pick.sexShort,
            status: pick.status,
            count: 0,
          };
        }
        nextByKey[key] = {
          ...nextByKey[key],
          count: nextByKey[key].count + 1,
        };
      }
      return {
        total: prev.total + count,
        byKey: nextByKey,
      };
    });
  };

  const dynamicInsight = useMemo(() => {
    if (trait.pattern === 'y-holandric') {
      if (father.status === 'affected') {
        return 'El padre aporta su cromosoma Yᴴ al 100 % de los hijos varones. Todas las hijas reciben el cromosoma X materno y no expresan ni transmiten el carácter.';
      }
      return 'Ninguno de los progenitores porta el alelo Yᴴ. Toda la descendencia carece del rasgo holándrico.';
    }

    if (trait.pattern === 'x-recessive') {
      if (mother.status === 'affected' && father.status === 'normal') {
        return 'Herencia cruzada (criss-cross): la madre afectada (homocigota recesiva) transmite el alelo recesivo al 100 % de sus hijos varones, mientras que el padre sano protege fenotípicamente a todas sus hijas (100 % portadoras).';
      }
      if (mother.status === 'normal' && father.status === 'affected') {
        return 'El padre afectado nunca transmite el rasgo a sus hijos varones (a quienes da el Y), pero el 100 % de sus hijas heredan su cromosoma X variante y se convierten en portadoras obligadas.';
      }
      if (mother.status === 'carrier' && father.status === 'normal') {
        return 'Cruce clásico de portadora: la mitad de los hijos varones (50 % de los varones, 25 % del total) manifestarán el carácter, y la mitad de las hijas serán portadoras sanas.';
      }
      if (mother.status === 'carrier' && father.status === 'affected') {
        return 'En este cruce pueden nacer mujeres afectadas (25 % del total), ya que la hija recibe un alelo recesivo tanto de su madre portadora como de su padre afectado.';
      }
    }

    if (trait.pattern === 'x-dominant') {
      if (father.status === 'affected' && mother.status === 'normal') {
        return 'Patrón diagnóstico dominante ligado al X: el padre afectado transmite el carácter al 100 % de sus hijas y al 0 % de sus hijos varones.';
      }
      if (mother.status === 'affected') {
        return 'Al ser un alelo dominante en el cromosoma X, no existen portadores asintomáticos: cualquier hijo o hija que herede el cromosoma dominante manifestará el rasgo.';
      }
    }

    if (trait.pattern === 'x-codominant') {
      return 'Cada célula de una gata heterocigota (XᴺXᴼ) inactiva aleatoriamente uno de los dos cromosomas X (corpúsculo de Barr), originando parches de pelo negro y naranja (fenotipo carey).';
    }

    return trait.biologicalNote;
  }, [trait, mother, father]);

  return (
    <section className="max-w-7xl mx-auto px-4 sm:px-6 lg:px-8 py-6 sm:py-8">
      {/* Encabezado compacto del laboratorio */}
      <div className="mb-6 flex flex-col gap-1.5">
        <div className="flex flex-wrap items-center gap-2 text-xs text-slate-500">
          <span>Laboratorio interactivo</span>
          <span aria-hidden="true">·</span>
          <span>{trait.organism}</span>
          <span aria-hidden="true">·</span>
          <span className="font-medium text-sky-800">{trait.patternLabel}</span>
        </div>
        <h1 className="font-display text-2xl sm:text-3xl font-semibold tracking-tight text-slate-900">
          Simulador de Cruces Ligados al Sexo
        </h1>
        <p className="text-sm sm:text-base text-slate-600 max-w-3xl">
          Selecciona un carácter biológico y ajusta los genotipos de la madre (XX) y del padre (XY) para visualizar la segregación cromosómica en el cuadro de Punnett y simular descendencia real.
        </p>
      </div>

      {/* Layout de dos zonas: Escenario interactivo (izquierda 65%) + Controles (derecha 35%) */}
      <div className="grid grid-cols-1 lg:grid-cols-12 gap-6 items-start">
        {/* ZONA IZQUIERDA: Escenario Interactivo */}
        <div className="lg:col-span-8 space-y-6">
          {/* Pareja parental y cromosomas */}
          <div className="bg-white border border-slate-200 rounded-xl p-5 sm:p-6">
            <div className="flex items-center justify-between gap-4 mb-4">
              <h2 className="font-display text-base font-semibold text-slate-900">
                01. Constitución cromosómica parental (P)
              </h2>
              <span className="text-xs text-slate-500 font-mono">
                Alelos: {trait.dominantSymbol} / {trait.recessiveSymbol}
              </span>
            </div>

            <div className="grid grid-cols-1 sm:grid-cols-2 gap-4">
              {/* Madre */}
              <div className="rounded-lg border border-slate-200 bg-slate-50/70 p-4 flex items-center gap-4">
                <ChromosomePair alleles={mother.gametes} pattern={trait.pattern} size="sm" />
                <div className="min-w-0">
                  <div className="text-xs font-medium text-slate-500">Progenitor femenino (XX)</div>
                  <div className="font-mono text-xl font-semibold text-slate-900 mt-0.5">
                    {mother.genotype}
                  </div>
                  <div className="text-xs text-slate-700 mt-1">{mother.phenotype}</div>
                </div>
              </div>

              {/* Padre */}
              <div className="rounded-lg border border-slate-200 bg-slate-50/70 p-4 flex items-center gap-4">
                <ChromosomePair alleles={father.gametes} pattern={trait.pattern} size="sm" />
                <div className="min-w-0">
                  <div className="text-xs font-medium text-slate-500">Progenitor masculino (XY)</div>
                  <div className="font-mono text-xl font-semibold text-slate-900 mt-0.5">
                    {father.genotype}
                  </div>
                  <div className="text-xs text-slate-700 mt-1">{father.phenotype}</div>
                </div>
              </div>
            </div>
          </div>

          {/* Cuadro de Punnett interactivo */}
          <div className="bg-white border border-slate-200 rounded-xl p-5 sm:p-6">
            <div className="flex flex-wrap items-center justify-between gap-3 mb-5">
              <div>
                <h2 className="font-display text-base font-semibold text-slate-900">
                  02. Cuadro de Punnett (Generación F₁)
                </h2>
                <p className="text-xs text-slate-500 mt-0.5">
                  Haz clic en cualquier casilla para inspeccionar la fusión de gametos.
                </p>
              </div>
              <div className="text-xs text-slate-600 tabular-nums">
                Cada casilla = <span className="font-mono font-semibold text-slate-900">25 % (1/4)</span>
              </div>
            </div>

            <div className="grid grid-cols-1 xl:grid-cols-12 gap-6 items-start">
              {/* Matriz Punnett */}
              <div className="xl:col-span-7 overflow-x-auto">
                <div className="min-w-[300px] grid grid-cols-[88px_1fr_1fr] gap-2.5 items-stretch">
                  {/* Esquina superior izquierda */}
                  <div className="flex flex-col items-center justify-center rounded-lg bg-slate-50 border border-slate-200 p-2 text-center">
                    <span className="text-[11px] font-medium text-slate-500">Gametos</span>
                    <span className="text-xs font-semibold text-slate-700">♀ \ ♂</span>
                  </div>

                  {/* Gametos padre (columnas) */}
                  {father.gametes.map((fg, colIdx) => (
                    <div
                      key={`f-gam-${colIdx}`}
                      className="rounded-lg bg-slate-100/80 border border-slate-200 px-3 py-2.5 text-center"
                    >
                      <div className="text-[11px] text-slate-500">Espermatozoide</div>
                      <div className="font-mono text-lg font-semibold text-slate-900">
                        {fg.label}
                      </div>
                      <div className="text-[11px] text-slate-600 truncate">{fg.shortName}</div>
                    </div>
                  ))}

                  {/* Filas (gametos madre + celdas F1) */}
                  {mother.gametes.map((mg, rowIdx) => (
                    <React.Fragment key={`row-${rowIdx}`}>
                      <div className="rounded-lg bg-slate-100/80 border border-slate-200 px-2 py-3 flex flex-col items-center justify-center text-center">
                        <div className="text-[11px] text-slate-500">Óvulo</div>
                        <div className="font-mono text-lg font-semibold text-slate-900">
                          {mg.label}
                        </div>
                      </div>

                      {father.gametes.map((_, colIdx) => {
                        const cellIdx = rowIdx * 2 + colIdx;
                        const cell = punnettOutcomes[cellIdx];
                        const meta = STATUS_META[cell.status];
                        const isSelected = selectedCellIdx === cellIdx;

                        return (
                          <button
                            key={cell.id}
                            type="button"
                            onClick={() => setSelectedCellIdx(cellIdx)}
                            className={`text-left rounded-lg border p-3.5 transition-all cursor-pointer focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-sky-600 ${
                              meta.bgClass
                            } ${
                              isSelected
                                ? 'border-sky-700 ring-2 ring-sky-700/20'
                                : `${meta.borderClass} hover:border-slate-400`
                            }`}
                          >
                            <div className="flex items-center justify-between gap-2">
                              <span className="font-mono text-lg font-semibold text-slate-900">
                                {cell.genotype}
                              </span>
                              <span className="text-xs font-mono tabular-nums text-slate-500">
                                25 %
                              </span>
                            </div>
                            <div className="mt-1.5 flex items-center gap-1.5">
                              <StatusGlyph status={cell.status} />
                              <span className={`text-xs font-medium ${meta.textClass}`}>
                                {cell.sexShort}
                              </span>
                            </div>
                            <div className="mt-1 text-xs text-slate-700 leading-snug">
                              {cell.phenotype}
                            </div>
                          </button>
                        );
                      })}
                    </React.Fragment>
                  ))}
                </div>
              </div>

              {/* Inspector de casilla seleccionada */}
              <div className="xl:col-span-5 rounded-lg border border-slate-200 bg-slate-50/70 p-4">
                <div className="text-xs font-medium text-slate-500 mb-2">
                  Detalle de fecundación seleccionada
                </div>
                <div className="flex items-center gap-4 mb-3">
                  <ChromosomePair
                    alleles={[inspectedOutcome.motherGamete, inspectedOutcome.fatherGamete]}
                    pattern={trait.pattern}
                    size="sm"
                  />
                  <div>
                    <div className="font-mono text-2xl font-semibold text-slate-900">
                      {inspectedOutcome.genotype}
                    </div>
                    <div className="text-xs text-slate-600 mt-0.5">
                      {inspectedOutcome.sex}
                    </div>
                  </div>
                </div>

                <div className="border-t border-slate-200 pt-3 space-y-2 text-xs">
                  <div className="flex justify-between gap-2">
                    <span className="text-slate-500">Óvulo materno</span>
                    <span className="font-mono font-medium text-slate-800">
                      {inspectedOutcome.motherGamete.label} ({inspectedOutcome.motherGamete.shortName})
                    </span>
                  </div>
                  <div className="flex justify-between gap-2">
                    <span className="text-slate-500">Espermatozoide paterno</span>
                    <span className="font-mono font-medium text-slate-800">
                      {inspectedOutcome.fatherGamete.label} ({inspectedOutcome.fatherGamete.shortName})
                    </span>
                  </div>
                  <div className="flex justify-between gap-2 pt-1 border-t border-slate-200/80">
                    <span className="text-slate-500">Fenotipo resultante</span>
                    <span className="font-medium text-slate-900 text-right">
                      {inspectedOutcome.phenotype}
                    </span>
                  </div>
                </div>
              </div>
            </div>

            {/* Tabla de proporciones esperadas (Total vs Por Sexo) */}
            <div className="mt-6 pt-5 border-t border-slate-200">
              <h3 className="text-xs font-semibold text-slate-700 mb-3">
                Proporciones teóricas esperadas (Total vs. Condicionadas por sexo)
              </h3>
              <div className="grid grid-cols-2 sm:grid-cols-4 gap-3">
                <div className="rounded-lg border border-slate-200 bg-slate-50/50 p-3">
                  <div className="text-xs text-slate-500">Descendencia afectada</div>
                  <div className="font-mono text-xl font-semibold text-slate-900 tabular-nums mt-0.5">
                    {summary.affectedPct} %
                  </div>
                  <div className="text-[11px] text-slate-500 mt-0.5">Sobre el total F₁</div>
                </div>
                <div className="rounded-lg border border-slate-200 bg-slate-50/50 p-3">
                  <div className="text-xs text-slate-500">
                    {trait.pattern === 'x-codominant' ? 'Gatas carey (mosaico)' : 'Mujeres portadoras'}
                  </div>
                  <div className="font-mono text-xl font-semibold text-slate-900 tabular-nums mt-0.5">
                    {trait.pattern === 'x-codominant' ? summary.mosaicPct : summary.carrierPct} %
                  </div>
                  <div className="text-[11px] text-slate-500 mt-0.5">Sobre el total F₁</div>
                </div>
                <div className="rounded-lg border border-slate-200 bg-slate-50/50 p-3">
                  <div className="text-xs text-slate-500">Entre los hijos varones</div>
                  <div className="font-mono text-xl font-semibold text-rose-700 tabular-nums mt-0.5">
                    {summary.affectedAmongMalesPct} %
                  </div>
                  <div className="text-[11px] text-slate-500 mt-0.5">Afectados (solo XY)</div>
                </div>
                <div className="rounded-lg border border-slate-200 bg-slate-50/50 p-3">
                  <div className="text-xs text-slate-500">Entre las hijas mujeres</div>
                  <div className="font-mono text-xl font-semibold text-sky-800 tabular-nums mt-0.5">
                    {summary.affectedAmongFemalesPct} %
                  </div>
                  <div className="text-[11px] text-slate-500 mt-0.5">
                    {trait.pattern === 'x-recessive'
                      ? `Portadoras: ${summary.carrierAmongFemalesPct} %`
                      : trait.pattern === 'x-codominant'
                        ? `Carey: ${summary.mosaicAmongFemalesPct} %`
                        : 'Afectadas (solo XX)'}
                  </div>
                </div>
              </div>
            </div>
          </div>

          {/* Simulador de muestreo aleatorio */}
          <div className="bg-white border border-slate-200 rounded-xl p-5 sm:p-6">
            <div className="flex flex-wrap items-center justify-between gap-4 mb-4">
              <div>
                <h2 className="font-display text-base font-semibold text-slate-900 flex items-center gap-2">
                  <Users className="w-4 h-4 text-sky-700" aria-hidden="true" />
                  03. Simulador de muestreo probabilístico
                </h2>
                <p className="text-xs text-slate-500 mt-0.5">
                  Genera descendencia al azar para comprobar cómo las frecuencias observadas convergen hacia la predicción teórica.
                </p>
              </div>
              <div className="flex flex-wrap items-center gap-2">
                <button
                  type="button"
                  onClick={() => simulateOffspring(1)}
                  className="px-3 py-1.5 text-xs font-medium rounded-lg border border-slate-300 bg-white hover:bg-slate-50 text-slate-800 transition-colors whitespace-nowrap shrink-0"
                >
                  +1 descendiente
                </button>
                <button
                  type="button"
                  onClick={() => simulateOffspring(20)}
                  className="px-3 py-1.5 text-xs font-medium rounded-lg border border-slate-300 bg-white hover:bg-slate-50 text-slate-800 transition-colors whitespace-nowrap shrink-0"
                >
                  +20 descendientes
                </button>
                <button
                  type="button"
                  onClick={() => simulateOffspring(100)}
                  className="px-3 py-1.5 text-xs font-medium rounded-lg bg-sky-700 hover:bg-sky-800 text-white transition-colors whitespace-nowrap shrink-0"
                >
                  +100 descendientes
                </button>
                {sampleTallies.total > 0 && (
                  <button
                    type="button"
                    onClick={() => setSampleTallies({ total: 0, byKey: {} })}
                    aria-label="Reiniciar muestreo"
                    className="p-1.5 rounded-lg border border-slate-200 text-slate-500 hover:text-slate-800 hover:bg-slate-50 transition-colors"
                  >
                    <RotateCcw className="w-4 h-4" />
                  </button>
                )}
              </div>
            </div>

            {sampleTallies.total === 0 ? (
              <div className="rounded-lg border border-dashed border-slate-300 bg-slate-50/50 py-6 px-4 text-center text-xs text-slate-500">
                Pulsa uno de los botones superiores para simular nacimientos independientes según las probabilidades del cuadro de Punnett.
              </div>
            ) : (
              <div className="space-y-3">
                <div className="flex items-center justify-between text-xs text-slate-600">
                  <span>Muestra acumulada</span>
                  <span className="font-mono font-semibold text-slate-900 tabular-nums">
                    n = {sampleTallies.total} individuos
                  </span>
                </div>
                <div className="space-y-2">
                  {Object.values(sampleTallies.byKey)
                    .sort((a, b) => b.count - a.count)
                    .map((item) => {
                      const pct = Math.round((item.count / sampleTallies.total) * 1000) / 10;
                      const barColor =
                        item.status === 'affected'
                          ? 'bg-rose-600'
                          : item.status === 'carrier'
                            ? 'bg-amber-500'
                            : item.status === 'mosaic'
                              ? 'bg-orange-500'
                              : 'bg-sky-600';
                      return (
                        <div key={`${item.genotype}-${item.label}`} className="space-y-1">
                          <div className="flex items-center justify-between text-xs gap-2">
                            <div className="flex items-center gap-2 min-w-0">
                              <StatusGlyph status={item.status} />
                              <span className="font-mono font-semibold text-slate-900 shrink-0">
                                {item.genotype}
                              </span>
                              <span className="text-slate-600 truncate">{item.label}</span>
                            </div>
                            <span className="font-mono text-slate-800 tabular-nums shrink-0">
                              {item.count} ({pct.toFixed(1)} %)
                            </span>
                          </div>
                          <div className="h-2 w-full rounded-full bg-slate-100 overflow-hidden">
                            <div
                              className={`h-full rounded-full transition-all duration-200 ${barColor}`}
                              style={{ width: `${Math.min(100, pct)}%` }}
                            />
                          </div>
                        </div>
                      );
                    })}
                </div>
              </div>
            )}
          </div>
        </div>

        {/* ZONA DERECHA: Panel de Control y Lectura Conceptual */}
        <aside className="lg:col-span-4 space-y-5 lg:sticky lg:top-24">
          {/* Selector de carácter */}
          <div className="bg-white border border-slate-200 rounded-xl p-5">
            <label
              htmlFor="trait-selector"
              className="block font-display text-sm font-semibold text-slate-900 mb-2"
            >
              Carácter biológico
            </label>
            <select
              id="trait-selector"
              value={trait.id}
              onChange={(e) => handleSelectTrait(e.target.value)}
              className="w-full rounded-lg border border-slate-300 bg-white px-3 py-2.5 text-sm text-slate-900 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-sky-600"
            >
              {TRAITS.map((t) => (
                <option key={t.id} value={t.id}>
                  {t.name}
                </option>
              ))}
            </select>
            <p className="mt-2.5 text-xs text-slate-600 leading-relaxed">
              {trait.summary}
            </p>
          </div>

          {/* Selectores de genotipo parental */}
          <div className="bg-white border border-slate-200 rounded-xl p-5 space-y-4">
            <h2 className="font-display text-sm font-semibold text-slate-900">
              Configuración de progenitores
            </h2>

            <div>
              <div className="text-xs font-medium text-slate-600 mb-1.5">
                Genotipo de la madre (XX)
              </div>
              <div className="grid grid-cols-1 gap-1.5">
                {trait.motherOptions.map((opt, idx) => {
                  const active = idx === safeMotherIdx;
                  return (
                    <button
                      key={opt.id}
                      type="button"
                      onClick={() => handleMotherChange(idx)}
                      className={`w-full text-left px-3 py-2 rounded-lg border text-xs transition-colors flex items-center justify-between gap-2 ${
                        active
                          ? 'bg-sky-50 border-sky-700 text-sky-950 font-medium'
                          : 'bg-white border-slate-200 text-slate-700 hover:bg-slate-50'
                      }`}
                    >
                      <span className="truncate">{opt.phenotype}</span>
                      <span className="font-mono font-semibold shrink-0">{opt.genotype}</span>
                    </button>
                  );
                })}
              </div>
            </div>

            <div className="pt-2 border-t border-slate-100">
              <div className="text-xs font-medium text-slate-600 mb-1.5">
                Genotipo del padre (XY)
              </div>
              <div className="grid grid-cols-1 gap-1.5">
                {trait.fatherOptions.map((opt, idx) => {
                  const active = idx === safeFatherIdx;
                  return (
                    <button
                      key={opt.id}
                      type="button"
                      onClick={() => handleFatherChange(idx)}
                      className={`w-full text-left px-3 py-2 rounded-lg border text-xs transition-colors flex items-center justify-between gap-2 ${
                        active
                          ? 'bg-sky-50 border-sky-700 text-sky-950 font-medium'
                          : 'bg-white border-slate-200 text-slate-700 hover:bg-slate-50'
                      }`}
                    >
                      <span className="truncate">{opt.phenotype}</span>
                      <span className="font-mono font-semibold shrink-0">{opt.genotype}</span>
                    </button>
                  );
                })}
              </div>
            </div>
          </div>

          {/* Interpretación biológica dinámica */}
          <div className="bg-white border border-slate-200 rounded-xl p-5">
            <div className="flex items-center gap-2 text-slate-900 font-display text-sm font-semibold mb-2">
              <Dna className="w-4 h-4 text-sky-700" aria-hidden="true" />
              Interpretación del cruce actual
            </div>
            <p className="text-xs text-slate-700 leading-relaxed">
              {dynamicInsight}
            </p>
            <div className="mt-3 pt-3 border-t border-slate-100 text-xs text-slate-500 leading-relaxed">
              {trait.biologicalNote}
            </div>
          </div>
        </aside>
      </div>
    </section>
  );
};
