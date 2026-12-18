/* 1. We read the hourly R matrices by column and store adjacent units for each hour.
 * We express generation, storage flows and imports in MWh per hourly interval. */
#include <math.h>
#include <stddef.h>
#include <stdlib.h>
#include <stdint.h>

static inline double hi(double a, double b) { return a > b ? a : b; }
static inline double lo(double a, double b) { return a < b ? a : b; }

enum { LOAD, BIO, ENERGY, POWER, GAS, SPOT, OLD_MAX };
enum { SOC, CHARGE, DISCHARGE, BIO_USED, GAS_USED, SPOT_USED, FLOOR,
       OLD_FLEX, REQUEST, OLD_TOTAL, NCOL };
#define X(k) input[(size_t)(k)*n+t]
#define Y(k) output[(size_t)(k)*n+t]
#define IDX(t,j) ((size_t)(t)*m+(j))
#define FAIL(k) do { *status=(k); goto finish; } while(0)

/* 2. We set m to zero for the initial schedule. For reconciliation we pass the
 * first fleet requests and the sampled unit rows in ascending capacity factor
 * and unit ID order. We convert the hour and unit indices from R's one-based convention. */
void phased_dispatch(int *dims, double *input, double *eff, double *target,
    int *hours, int *units, double *available, double *bounds,
    double *used, double *generation, double *output, int *status) {
    const int n=dims[0], m=dims[1], rows=dims[2];
    const double eta=*eff, tol=1e-7;
    int *first=NULL, *last=NULL;
    double *next=NULL, *prev=NULL;
    unsigned char *observed=NULL;
    *status=0;
    if (n<1 || m<0 || rows<0 || (!m && rows) || !(eta>0 && eta<=1) ||
        (m && (size_t)n>SIZE_MAX/(size_t)m)) FAIL(1);
    if (m) {
        first=calloc(m,sizeof(int)); last=calloc(m,sizeof(int));
        next=calloc(m,sizeof(double)); prev=calloc(m,sizeof(double));
        observed=calloc((size_t)n*m,sizeof(unsigned char));
        if (!first || !last || !next || !prev || !observed) FAIL(2);
        for (int j=0;j<m;j++) {
            if (bounds[j]<0 || bounds[j+m]<bounds[j] || bounds[j+2*m]<0) FAIL(3);
            first[j]=n; last[j]=-1;
        }

        /* 3. We traverse each hour in reverse order to allocate high capacity factors
         * first and break ties by unit ID without repeating the sort or the draws. */
        int current=n;
        double need=0;
        for (int k=rows-1;k>=0;k--) {
            int t=hours[k]-1, j=units[k]-1;
            if (t<0 || t>=n || j<0 || j>=m || t>current ||
                observed[IDX(t,j)] || available[k]<0) FAIL(4);
            if (current!=t) { current=t; need=target[t]; }
            observed[IDX(t,j)]=1;
            first[j]=t;
            if (last[j]<0) last[j]=t;
            used[k]=lo(need,lo(bounds[j+m],available[k]));
            need-=used[k];
            generation[IDX(t,j)]=used[k];
        }

        /* 4. We work backward within each unit's observed span to protect future ramp targets.
         * We retain required output and leave the remaining generation flexible. */
        for (int t=n-1;t>=0;t--) {
            for (int j=0;j<m;j++) {
                if (t<first[j] || t>last[j]) continue;
                size_t k=IDX(t,j);
                double required=hi(0,next[j]-bounds[j+2*m]);
                if (required<1e-10) required=0;
                if (observed[k] || required>0) required=hi(required,bounds[j]);
                next[j]=hi(required,generation[k]);
                generation[k]=required;
            }
        }
    }

    double soc=0;
    int begin=0;
    for (int t=0;t<n;t++) {
        int end=begin;
        while (end<rows && hours[end]==t+1) end++;
        double reserve=0;
        for (int j=0;j<m;j++) {
            if (t<first[j] || t>last[j]) continue;
            size_t k=IDX(t,j);
            double floor=hi(generation[k],prev[j]-bounds[j+2*m]);
            if (!observed[k] && floor<1e-10) floor=0;
            if (floor>0) floor=hi(floor,bounds[j]);
            generation[k]=floor;
            reserve+=floor;
        }
        if (X(BIO)<0 || X(POWER)<0 || X(ENERGY)<0 || X(GAS)<0 ||
            X(SPOT)<0 || X(OLD_MAX)<0) FAIL(5);
        /* 5. We reserve mandatory unit output before applying the shared dispatch order.
         * We charge only from excess clean generation and contracted imports. */
        double residual=hi(0,X(LOAD)-reserve);
        Y(FLOOR)=reserve;
        Y(BIO_USED)=lo(X(BIO),residual);
        residual-=Y(BIO_USED);
        soc=lo(soc,X(ENERGY));
        Y(CHARGE)=lo(hi(0,-X(LOAD)),lo(X(POWER),hi(0,X(ENERGY)-soc)/eta));
        Y(DISCHARGE)=lo(residual,lo(X(POWER),soc*eta));
        soc=lo(X(ENERGY),hi(0,soc+Y(CHARGE)*eta-Y(DISCHARGE)/eta));
        Y(SOC)=soc;
        residual-=Y(DISCHARGE);
        Y(GAS_USED)=lo(X(GAS),residual);
        residual-=Y(GAS_USED);
        Y(SPOT_USED)=lo(X(SPOT),residual);
        residual-=Y(SPOT_USED);
        double need=lo(hi(0,X(OLD_MAX)-reserve),residual);
        Y(REQUEST)=reserve+need;

        /* 6. We dispatch flexible existing units only for demand left after spot purchases.
         * We cap each addition at the initial allocation less its required output. */
        double flex=0;
        for (int k=end-1;k>=begin && need>0;k--) {
            int j=units[k]-1;
            size_t pos=IDX(t,j);
            double add=lo(need,hi(0,used[k]-generation[pos]));
            generation[pos]+=add; flex+=add; need-=add;
        }
        Y(OLD_FLEX)=flex;
        Y(OLD_TOTAL)=reserve+flex;
        for (int j=0;j<m;j++) {
            if (t<first[j] || t>last[j]) continue;
            double g=generation[IDX(t,j)];
            if (g<0 || g>bounds[j+m]+tol ||
                ((observed[IDX(t,j)] || g>0) && g<bounds[j]-tol)) FAIL(6);
            if (t>first[j] && fabs(g-prev[j])>bounds[j+2*m]+tol) FAIL(7);
            prev[j]=g;
        }
        begin=end;
    }
finish:
    free(first); free(last); free(next); free(prev); free(observed);
}
