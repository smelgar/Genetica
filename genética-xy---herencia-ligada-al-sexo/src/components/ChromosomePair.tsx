import React from 'react';
import { AlleleOption, InheritancePattern } from '../data/genetics';

interface ChromosomePairProps {
  alleles: [AlleleOption, AlleleOption];
  pattern: InheritancePattern;
  size?: 'sm' | 'md';
}

export const ChromosomePair: React.FC<ChromosomePairProps> = ({
  alleles,
  pattern,
  size = 'md',
}) => {
  const height = size === 'sm' ? 68 : 88;
  const width = size === 'sm' ? 84 : 108;

  const renderChromosome = (allele: AlleleOption, xOffset: number, idx: number) => {
    const isY = allele.chromosome === 'Y';
    const isAffected = allele.isAffected;

    // Differential locus region on X (top arm) vs Y (short arm)
    const showLocus =
      pattern === 'y-holandric' ? isY : !isY;

    const strokeColor = isY
      ? isAffected
        ? '#b45309'
        : '#475569'
      : isAffected
        ? '#dc2626'
        : '#0284c7';

    const fillColor = isY
      ? isAffected
        ? '#fef3c7'
        : '#f1f5f9'
      : isAffected
        ? '#fee2e2'
        : '#e0f2fe';

    const bandColor = isAffected ? '#dc2626' : '#0284c7';

    if (isY) {
      return (
        <g key={idx} transform={`translate(${xOffset}, 0)`}>
          {/* Cromosoma Y (más corto) */}
          <rect
            x="6"
            y="28"
            width="16"
            height="42"
            rx="8"
            fill={fillColor}
            stroke={strokeColor}
            strokeWidth="2"
          />
          {/* Centrómero */}
          <line x1="6" y1="42" x2="22" y2="42" stroke={strokeColor} strokeWidth="1.5" />
          {/* Locus diferencial del Y si el patrón es holándrico */}
          {showLocus && (
            <rect
              x="7"
              y="32"
              width="14"
              height="6"
              rx="2"
              fill={isAffected ? '#d97706' : '#64748b'}
            />
          )}
          <text
            x="14"
            y="84"
            textAnchor="middle"
            className="fill-slate-800 font-mono text-[11px] font-semibold"
          >
            {allele.label}
          </text>
        </g>
      );
    }

    return (
      <g key={idx} transform={`translate(${xOffset}, 0)`}>
        {/* Cromosoma X (más largo) */}
        <rect
          x="6"
          y="6"
          width="18"
          height="64"
          rx="9"
          fill={fillColor}
          stroke={strokeColor}
          strokeWidth="2"
        />
        {/* Centrómero */}
        <line x1="6" y1="30" x2="24" y2="30" stroke={strokeColor} strokeWidth="1.5" />
        {/* Banda del locus en la región diferencial del X */}
        {showLocus && (
          <>
            <rect
              x="7"
              y="14"
              width="16"
              height="7"
              rx="2"
              fill={bandColor}
            />
            {isAffected && (
              <circle cx="15" cy="17.5" r="1.5" fill="#ffffff" />
            )}
          </>
        )}
        <text
          x="15"
          y="84"
          textAnchor="middle"
          className="fill-slate-800 font-mono text-[11px] font-semibold"
        >
          {allele.label}
        </text>
      </g>
    );
  };

  return (
    <svg
      width={width}
      height={height}
      viewBox="0 0 100 90"
      role="img"
      aria-label={`Par cromosómico ${alleles[0].label}${alleles[1].label}`}
      className="shrink-0 select-none"
    >
      {renderChromosome(alleles[0], 14, 0)}
      {renderChromosome(alleles[1], 54, 1)}
    </svg>
  );
};
